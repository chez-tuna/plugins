# The Tuna that runs the tests: the installed one, or a local build of
# the program, as make test TUNA=../tuna/build/bin/tuna.
TUNA ?= tuna

.PHONY: test test-affected

test:
	$(TUNA) --test tests plugins/*

# A change outside plugins/ and tests/, but for the README and the
# example configuration, may reach any plugin's tests, so it runs them
# all. Git drops a path an excluding pathspec matches.
OUTSIDE_PLUGINS := . ':!plugins' ':!tests' ':!README.md' ':!.gitignore' ':!init.example.ss'

test-affected:
	@[ -n '$(BASE)' ] || { echo "make test-affected needs BASE, such as BASE=origin/main" >&2; exit 2; }; \
	base=$$(git merge-base '$(BASE)' HEAD) || exit 1; \
	changed() { git diff --no-renames --name-only "$$base" -- "$$@"; git ls-files --others --exclude-standard -- "$$@"; }; \
	all=$$(changed $(OUTSIDE_PLUGINS) | head -n 1); \
	if [ -n "$$all" ]; then \
	  echo "every plugin test: $$all changed since $(BASE)"; exec $(TUNA) --test tests plugins/*; \
	fi; \
	exec $(TUNA) --test --affected='$(BASE)' tests plugins/*
