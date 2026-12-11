.PHONY: clean test release

clean:
	find . \( -name '*.hi' -or -name '*.o' \) -and -not -path '*/\.*' -delete

test:
	cabal test all

release:
	nix develop --command scripts/release.sh --publish
