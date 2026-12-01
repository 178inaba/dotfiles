# Homebrew isn't on PATH yet on a fresh machine (zsh/.zprofile applies only after
# `stow`), so add it here for `make install` itself.
export PATH := /opt/homebrew/bin:$(PATH)

PACKAGES := tmux git vim zsh claude ghostty herdr
HERDR_SKILL := claude/.claude/skills/herdr/SKILL.md

.PHONY: install bundle herdr-skill stow mise build

# Every step is idempotent, so the same target serves a fresh machine and a pull.
install: bundle
	$(MAKE) -j stow mise build

bundle:
	brew bundle install

# herdr ships its agent skill inside the binary, so the copy has to be the one the
# installed herdr prints. Written through a temporary file so that a failing or
# empty `herdr --skill` leaves an existing SKILL.md untouched and creates none.
herdr-skill:
	mkdir -p $(dir $(HERDR_SKILL))
	herdr --skill > $(HERDR_SKILL).tmp && test -s $(HERDR_SKILL).tmp || { rm -f $(HERDR_SKILL).tmp; exit 1; }
	mv $(HERDR_SKILL).tmp $(HERDR_SKILL)

# herdr keeps its sockets, logs and session state next to config.toml, so
# ~/.config/herdr has to be a real directory: stow would otherwise fold it into
# a symlink and herdr would write all of that into this repository.
stow: herdr-skill
	mkdir -p ~/.config/herdr
	stow -R $(PACKAGES)

mise:
	mise -C go install

# GOBIN, not ~/go/bin, for the `gh` shim below: that's a shared namespace where a
# stray `go install github.com/cli/cli/v2/cmd/gh@latest` would overwrite the shim.
build:
	go -C go install ./cmd/ccx
	mkdir -p ~/.local/shims
	GOBIN=~/.local/shims go -C go install ./cmd/gh
