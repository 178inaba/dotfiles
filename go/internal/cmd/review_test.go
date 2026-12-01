package cmd

import (
	"bytes"
	"encoding/json/v2"
	"errors"
	"fmt"
	"io/fs"
	"net/http"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/google/go-cmp/cmp"

	"github.com/178inaba/dotfiles/go/internal/ghapi"
	"github.com/178inaba/dotfiles/go/internal/ghapi/ghapitest"
	"github.com/178inaba/dotfiles/go/internal/reviewprs"
)

// TestReviewVerifyComparesWithTheClaimReleased drives `ccx review verify` on a
// re-review request: the only review by this user predates the claim named, so
// the answer is no only if the claim time Release reads reaches VerifyPosted.
// Not parallel, for the reason TestCloneOptionsDataHome is not.
func TestReviewVerifyComparesWithTheClaimReleased(t *testing.T) {
	state := t.TempDir()
	t.Setenv("XDG_STATE_HOME", state)
	t.Setenv("CLAUDE_PID", "")

	taken := time.Now().UTC().Add(-10 * time.Minute)
	path, err := reviewprs.ClaimPath(state, "acme", "foo", 1)
	if err != nil {
		t.Fatalf("ClaimPath: %v", err)
	}
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatal(err)
	}
	claim := fmt.Sprintf(`{"owner":"acme","repo":"foo","number":1,"pid":0,"session_id":"s1","taken_at":%q,"token":"TOKEN"}`,
		taken.Format(time.RFC3339Nano))
	if err := os.WriteFile(path, []byte(claim), 0o644); err != nil {
		t.Fatal(err)
	}

	h := http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		switch r.URL.Path {
		case "/user":
			fmt.Fprint(w, `{"login":"me"}`)
		case "/repos/acme/foo/pulls/1/reviews":
			fmt.Fprintf(w, `[{"state":"APPROVED","submitted_at":%q,"user":{"login":"me","type":"User"}}]`,
				taken.Add(-time.Hour).Format(time.RFC3339))
		default:
			w.WriteHeader(http.StatusNotFound)
		}
	})
	deps := Deps{NewClient: func() (*ghapi.Client, error) { return ghapitest.New(t, h), nil }}

	var out, errOut bytes.Buffer
	if code := run(t.Context(), []string{"review", "verify", "acme/foo#1@TOKEN"}, strings.NewReader(""), &out, &errOut, deps); code != 0 {
		t.Fatalf("`ccx review verify` = %d, want 0: %s", code, errOut.String())
	}

	var got reviewprs.Verification
	if err := json.Unmarshal(out.Bytes(), &got); err != nil {
		t.Fatalf("output %s: %v", out.String(), err)
	}
	want := reviewprs.Verification{Results: []reviewprs.Result{{Owner: "acme", Repo: "foo", Number: 1}}, Warnings: []string{}}
	if diff := cmp.Diff(want, got); diff != "" {
		t.Errorf("`ccx review verify` (-want +got):\n%s", diff)
	}
	if _, err := os.Stat(path); !errors.Is(err, fs.ErrNotExist) {
		t.Errorf("the claim named is still there: %v", err)
	}
}

// TestCloneOptionsDataHome pins where the review workspace goes. Not parallel,
// and the reason this lives here rather than in reviewprs: t.Setenv changes the
// whole process, so the package the clone is implemented in takes the directory
// as a parameter and only this thin reader touches the environment.
func TestCloneOptionsDataHome(t *testing.T) {
	home := t.TempDir()
	t.Setenv("HOME", home)

	t.Run("XDG_DATA_HOME wins", func(t *testing.T) {
		xdg := t.TempDir()
		t.Setenv("XDG_DATA_HOME", xdg)
		if got := cloneOptions().DataHome; got != xdg {
			t.Errorf("DataHome = %q, want %q", got, xdg)
		}
	})

	t.Run("without it the home directory", func(t *testing.T) {
		t.Setenv("XDG_DATA_HOME", "")
		want := filepath.Join(home, ".local", "share")
		if got := cloneOptions().DataHome; got != want {
			t.Errorf("DataHome = %q, want %q", got, want)
		}
	})

	t.Run("the host defaults to github.com", func(t *testing.T) {
		t.Setenv("GH_HOST", "")
		if got, want := cloneOptions().Host, "github.com"; got != want {
			t.Errorf("Host = %q, want %q", got, want)
		}
	})

	t.Run("GH_HOST is honoured", func(t *testing.T) {
		t.Setenv("GH_HOST", "github.example.com")
		if got, want := cloneOptions().Host, "github.example.com"; got != want {
			t.Errorf("Host = %q, want %q", got, want)
		}
	})
}

// TestClaimOptions pins where the holder of a claim comes from. Not parallel,
// for the reason TestCloneOptionsDataHome is not.
func TestClaimOptions(t *testing.T) {
	state := t.TempDir()
	t.Setenv("XDG_STATE_HOME", state)

	t.Run("inside Claude Code", func(t *testing.T) {
		t.Setenv("CLAUDE_PID", "4242")
		t.Setenv("CLAUDE_CODE_SESSION_ID", "session-1")
		got := claimOptions()
		if want := (reviewprs.Holder{PID: 4242, SessionID: "session-1"}); got.Holder != want {
			t.Errorf("Holder = %+v, want %+v", got.Holder, want)
		}
		if got.StateHome != state {
			t.Errorf("StateHome = %q, want %q", got.StateHome, state)
		}
	})

	for _, pid := range []string{"", "not a pid", "-1"} {
		t.Run("CLAUDE_PID="+pid, func(t *testing.T) {
			t.Setenv("CLAUDE_PID", pid)
			t.Setenv("CLAUDE_CODE_SESSION_ID", "")
			if got := claimOptions().Holder; got != (reviewprs.Holder{}) {
				t.Errorf("Holder = %+v, want none", got)
			}
		})
	}
}
