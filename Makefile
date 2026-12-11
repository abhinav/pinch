.PHONY: clean test

clean:
	find . \( -name '*.hi' -or -name '*.o' \) -and -not -path '*/\.*' -delete

test:
	cabal test all
