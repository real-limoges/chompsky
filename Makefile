.PHONY: check lint test setup

# Every check a push must pass; the pre-push hook and CI both run these targets.
check: lint test

lint:
	fourmolu --mode check src app test

test:
	cabal build all
	cabal test --test-show-details=direct --test-options=--timeout=2m

setup:
	git config core.hooksPath .githooks
