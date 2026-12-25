##
# Build LYAH web site from Markdown sources using Hakyll.
# Requires GHC and Cabal (for cabal-based builds) or Nix (for nix-based builds).
#

all: site
	./site build

site: site.hs lyah-site.cabal $(wildcard src/Lyah/*.hs)
	cabal build
	cp $$(cabal list-bin site) ./site

clean:
	rm -rf _site _cache _tmp
	cabal clean
	rm -f site

rebuild: clean site
	./site rebuild

watch: site
	./site watch

# Compare the GHCi sessions in the book with what GHCi really prints
check-ghci: site
	./site check-ghci

# Nix-based build rules
nix-build:
	nix-build

nix-site: nix-build
	result/bin/site build

nix-check-ghci: nix-build
	PATH="$$(nix-build --no-out-link -A ghci)/bin:$$PATH" result/bin/site check-ghci

nix-clean:
	rm -rf result _site _cache _tmp

# end
