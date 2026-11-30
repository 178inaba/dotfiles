// Package reviewprs is the /review-assigned-prs skill's view of GitHub.
//
// The skill runs on a loop: it asks which pull requests are waiting for this
// user's review, hands each to a subagent, and afterwards checks that the
// review it was told about actually reached GitHub. Both questions are here
// because both are the same judgement — whose reviews count as somebody
// else's — asked from opposite ends.
package reviewprs

import (
	"context"
	"fmt"
	"net/url"
	"regexp"
	"strconv"
	"time"

	"github.com/178inaba/dotfiles/go/internal/ghapi"
)

// PR is one pull request waiting for a review.
type PR struct {
	Owner  string `json:"owner"`
	Repo   string `json:"repo"`
	Number int    `json:"number"`
	URL    string `json:"url"`
	// The claim this run took on the pull request, present only in prs of
	// --claim. Hand it back as <owner>/<repo>#<number>@<claim> to
	// ccx review verify, which releases the claim only when it is still this
	// one.
	Claim string `json:"claim,omitzero"`
}

func (p PR) String() string { return Spec{Owner: p.Owner, Repo: p.Repo, Number: p.Number}.String() }

// Pending is the answer to "what should I review next".
type Pending struct {
	// The pull requests to review now. With --claim, the ones this run
	// claimed, which are this caller's to review and to release through
	// ccx review verify; without it, the ones nobody holds a live claim on.
	PRs []PR `json:"prs"`
	// The pull requests waiting for a review that somebody holds a live claim
	// on — a review already running, this session's earlier ones included.
	// They are not to be reviewed again until the claim is released or goes
	// stale.
	InFlight []PR `json:"in_flight"`
	// Degraded says that at least one pull request could not be judged, so the
	// list is a subset rather than the answer. The caller loops, and a loop
	// that cannot tell a short list from a complete one stops reviewing.
	Degraded bool `json:"degraded"`
	// What could not be judged, and each stale claim --claim took over, named
	// with the pull request and the claim it replaced. A takeover alone does
	// not make the run degraded.
	Warnings []string `json:"warnings"`
}

// userTTL is how long the authenticated user is cached for, which is what
// `gh api user --cache 24h` asked for. It is the one request in this package
// whose answer does not change between runs.
const userTTL = 24 * time.Hour

// pendingQuery is the search gh sent for
// `gh search prs --state=open --draft=false user-review-requested:@me`.
//
// Drafts are excluded by the server rather than afterwards, because the
// convention is that a draft is not asking for review yet; the author asking
// for one is what Ready for review means.
var pendingQuery = url.Values{
	"q":               {"( user-review-requested:@me ) draft:false state:open type:pr"},
	"advanced_search": {"true"},
	"page":            {"1"},
	"per_page":        {"30"},
}

// ListPending returns the pull requests this user should review, split by
// their claims. With take, each one that has no live claim is claimed for o's
// holder first; without it nothing is written.
//
// Two of them qualify: one nobody human has reviewed yet, and one this user has
// already reviewed and been asked for again. A pull request somebody else
// reviewed first is left alone, because piling a second review on top of theirs
// adds nothing the author asked for.
//
// This stays on the REST search endpoint rather than moving to GraphQL. The
// author it returns is matched against the login on each review, and REST
// spells a bot copilot[bot] on both sides where GraphQL spells it copilot on
// one — the two would stop matching, and every bot would start counting as a
// person.
func ListPending(ctx context.Context, c *ghapi.Client, o ClaimOptions, take bool) (Pending, error) {
	me, err := c.Viewer(ctx, userTTL)
	if err != nil {
		return Pending{}, err
	}

	var found struct {
		Items []searchItem `json:"items"`
	}
	if err := c.Get(ctx, "search/issues?"+pendingQuery.Encode(), &found); err != nil {
		return Pending{}, fmt.Errorf("search for review requests: %w", err)
	}

	out := Pending{PRs: []PR{}, InFlight: []PR{}}
	var wantedPRs []PR
	for _, item := range found.Items {
		pr := PR{Number: item.Number, URL: item.HTMLURL}
		if from, err := ghapi.RepoFromAPIURL(item.RepositoryURL); err == nil {
			pr.Owner, pr.Repo = from.Owner, from.Name
		}

		// A deleted account leaves no author to exclude, and without one every
		// reply the author left would count as somebody else's review. Failing
		// loudly beats silently widening the filter.
		if item.User == nil || item.User.Login == "" {
			out.degrade(fmt.Sprintf("missing author for %s/%s#%d", pr.Owner, pr.Repo, pr.Number))
			continue
		}

		reviews, err := reviewsOf(ctx, c, pr.Owner, pr.Repo, pr.Number)
		if err != nil {
			out.degrade(fmt.Sprintf("failed to fetch reviews for %s/%s#%d", pr.Owner, pr.Repo, pr.Number))
			continue
		}
		if wanted(reviews, me, item.User.Login) {
			wantedPRs = append(wantedPRs, pr)
		}
	}
	if err := o.sortClaims(wantedPRs, take, &out); err != nil {
		return Pending{}, err
	}
	return out, nil
}

func (p *Pending) degrade(warning string) {
	p.Degraded = true
	p.Warnings = append(p.Warnings, warning)
}

// wanted reports whether a pull request is one to review, given every review on
// it, the current user and the author.
//
// The author is not somebody else. GitHub records a reply in a review thread as
// a COMMENTED review, so an author who answered a bot's remark would otherwise
// read as a human reviewer and the pull request would be skipped.
func wanted(reviews []review, me, author string) bool {
	var others, mine bool
	for _, r := range reviews {
		if r.User.Type == "Bot" {
			continue
		}
		switch r.User.Login {
		case me:
			mine = true
		case author:
		default:
			others = true
		}
	}
	return !others || mine
}

// Result is whether one pull request carries a review this run posted.
type Result struct {
	Owner  string `json:"owner"`
	Repo   string `json:"repo"`
	Number int    `json:"number"`
	// Whether the pull request carries a submitted review by this user — not a
	// PENDING one — submitted at or after the time the claim named was taken.
	// Where there is no claim time (no claim named, or the claim named was not
	// the stored one) it is whether there is any such review, and true then
	// comes with a warning. False means no review from this run reached GitHub.
	Posted bool `json:"posted"`
}

// Verification is the answer to "did the reviews I was told about get posted".
type Verification struct {
	Results []Result `json:"results"`
	// At least one pull request could not be checked, and it is absent from
	// results rather than reported as unposted — not knowing is a third answer.
	Degraded bool `json:"degraded"`
	// What could not be checked, each posted: true that rests on any review by
	// this user rather than on one submitted after the claim was taken, and each
	// claim that was not released: a claim other than the one named — taken over
	// since — is left in place, and a pull request named without a claim that
	// still has a live one is reported. A claim left behind does not make the
	// run degraded.
	Warnings []string `json:"warnings"`
}

// Spec names one pull request on the command line, and carries the time of the
// claim Release released for it.
type Spec struct {
	Owner  string
	Repo   string
	Number int
	// Claim is the claim to release, empty where the caller names none.
	Claim string
	// TakenAt is when the claim named was taken, set by Release when that
	// claim was the stored one; zero where there is no claim time.
	TakenAt time.Time
}

func (s Spec) String() string { return fmt.Sprintf("%s/%s#%d", s.Owner, s.Repo, s.Number) }

// VerifyPosted checks that each named pull request carries a review by this
// user that this run posted.
//
// A spec with a claim time asks for a review submitted at or after it: the
// pull request may carry this user's earlier reviews, since the listing keeps
// a pull request whose author asked this user again. A spec without one — no
// claim named, or the claim named was not the stored one — can only ask
// whether there is any review by this user, and an answer of yes says so in a
// warning. Without this check a subagent that reported success without posting
// would leave the same pull request to be reviewed again on every iteration of
// the loop.
func VerifyPosted(ctx context.Context, c *ghapi.Client, specs []Spec) (Verification, error) {
	// Not the cached user: this runs once at the end of a loop iteration, and
	// a day-old answer to who is posting is not worth the risk of verifying
	// against the wrong login.
	me, err := c.Viewer(ctx, 0)
	if err != nil {
		return Verification{}, err
	}

	out := Verification{Results: []Result{}}
	for _, s := range specs {
		reviews, err := reviewsOf(ctx, c, s.Owner, s.Repo, s.Number)
		if err != nil {
			out.Degraded = true
			out.Warnings = append(out.Warnings, fmt.Sprintf("failed to fetch reviews for %s", s))
			continue
		}
		p := posted(reviews, me, s.TakenAt)
		if p && s.TakenAt.IsZero() {
			out.Warnings = append(out.Warnings, fmt.Sprintf("posted for %s rests on any review by this user, not on one submitted after the claim was taken: there is no claim time to compare with", s))
		}
		out.Results = append(out.Results, Result{
			Owner: s.Owner, Repo: s.Repo, Number: s.Number,
			Posted: p,
		})
	}
	return out, nil
}

// posted reports whether any of the reviews is a submitted one by me,
// submitted no earlier than since when since is not zero.
//
// A PENDING review is a draft only its author can see, left behind by a POST
// with no event. Counting it would report a review that nobody else can read as
// delivered, which is the failure this check exists to catch. since is cut to
// the second, the precision GitHub reports submitted_at in, and a review with
// no submission time is not counted against it.
func posted(reviews []review, me string, since time.Time) bool {
	since = since.Truncate(time.Second)
	for _, r := range reviews {
		if r.User.Login != me || r.State == "PENDING" {
			continue
		}
		if since.IsZero() {
			return true
		}
		if r.SubmittedAt != nil && !r.SubmittedAt.Before(since) {
			return true
		}
	}
	return false
}

// searchItem is one hit of the issue search. A pull request's own url is
// html_url; url is the api one, and it is the html one the caller opens.
type searchItem struct {
	Number  int    `json:"number"`
	HTMLURL string `json:"html_url"`
	// RepositoryURL is where the owner and the name come from: the search
	// results carry no nameWithOwner of their own.
	RepositoryURL string `json:"repository_url"`
	// User is null for an author whose account is gone.
	User *struct {
		Login string `json:"login"`
	} `json:"user"`
}

// review is one review on a pull request, as much of it as either question
// needs.
type review struct {
	State string `json:"state"`
	// SubmittedAt is null for a PENDING review.
	SubmittedAt *time.Time `json:"submitted_at"`
	User        struct {
		Login string `json:"login"`
		// Type tells a person from a bot. Copilot, github-actions and
		// CodeRabbit all review, and none of them is the human review this
		// skill is deciding whether to add to.
		Type string `json:"type"`
	} `json:"user"`
}

// reviewsOf reads every review on a pull request.
//
// All of them, not the first page: both questions here are "is there a review
// by X", and a pull request with thirty bot reviews would answer no to a
// question that should be yes.
func reviewsOf(ctx context.Context, c *ghapi.Client, owner, repo string, number int) ([]review, error) {
	return ghapi.GetAll[review](ctx, c, fmt.Sprintf("repos/%s/%s/pulls/%d/reviews", owner, repo, number))
}

// specPattern is the <owner>/<repo>#<number>[@<claim>] the caller names a pull
// request with. Neither a slash nor a hash nor whitespace may appear inside a
// name, and a number holds no @, so the separators stay unambiguous.
var specPattern = regexp.MustCompile(`^([^/#\s]+)/([^/#\s]+)#([0-9]+)(?:@(\S+))?$`)

// ParseSpec reads one <owner>/<repo>#<number>[@<claim>].
func ParseSpec(s string) (Spec, error) {
	m := specPattern.FindStringSubmatch(s)
	if m == nil {
		return Spec{}, fmt.Errorf("invalid PR spec: %s (expected <owner>/<repo>#<number>[@<claim>])", s)
	}
	n, err := strconv.Atoi(m[3])
	if err != nil {
		return Spec{}, fmt.Errorf("invalid PR spec: %s (expected <owner>/<repo>#<number>[@<claim>])", s)
	}
	return Spec{Owner: m[1], Repo: m[2], Number: n, Claim: m[4]}, nil
}
