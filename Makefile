.PHONY: build test bench repl clean bundle raymarcher publish-site demos demo shots

VERSION := 0.3.3.0
BUNDLE_DIR := bundles

build:
	cabal build all

test:
	cabal test all --test-show-details=streaming

# layoutz vs Bubble Tea, Brick and ratatui, see layoutz-hs/bench/README.md.
# Bubble Tea needs Go 1.21+ (newest ~/sdk/go*/bin/go, else `go`, or GO=...),
# ratatui needs cargo (or CARGO=...). Anything that fails to build is skipped.
GO ?= $(or $(shell ls $(HOME)/sdk/go*/bin/go 2>/dev/null | sort -V | tail -n 1),go)
CARGO ?= cargo
BENCH_BIN := $(CURDIR)/dist-newstyle/bench

bench:
	@mkdir -p $(BENCH_BIN); others=""; \
	if (cd layoutz-hs/bench/bubbletea && $(GO) build -o $(BENCH_BIN)/bubbletea-dashboard .); then \
		others="$$others --bubbletea $(BENCH_BIN)/bubbletea-dashboard"; \
	else echo "Could not build bench/bubbletea, leaving Bubble Tea out."; fi; \
	if (cd layoutz-hs/bench/brick && cabal build -v0 && cp "$$(cabal list-bin brick-dashboard)" $(BENCH_BIN)/brick-dashboard); then \
		others="$$others --brick $(BENCH_BIN)/brick-dashboard"; \
	else echo "Could not build bench/brick, leaving Brick out."; fi; \
	if (cd layoutz-hs/bench/ratatui && $(CARGO) build -q --release && cp target/release/ratatui-dashboard $(BENCH_BIN)/ratatui-dashboard); then \
		others="$$others --ratatui $(BENCH_BIN)/ratatui-dashboard"; \
	else echo "Could not build bench/ratatui, leaving ratatui out."; fi; \
	cabal bench layoutz-bench --benchmark-options="$$others --out $(CURDIR)/layoutz-hs/bench"

repl:
	cabal repl layoutz

raymarcher:
	cabal run raymarcher

clean:
	cabal clean
	rm -rf $(BUNDLE_DIR)

bundle: build
	@rm -rf $(BUNDLE_DIR) && mkdir -p $(BUNDLE_DIR)
	cabal sdist layoutz -o $(BUNDLE_DIR)
	@echo "\nBundle ready: $(BUNDLE_DIR)/"

publish-site:
	@echo "Publishing site to layoutz.dev..."
	rsync -avz index.html root@nargothrond.xyz:/var/www/layoutz.dev/
	@echo "Site published to https://layoutz.dev"

# Record every demo GIF into demos/
demos:
	./demos/generate.sh

# Record a single demo ... e.g: make demo TAPE=simple-game
demo:
	./demos/generate.sh $(TAPE)

# Render README screenshots from demos/shots/*.{hs,scala} into pix/ and layoutz-scala/pix/
shots:
	python3 demos/shots/render.py demos/shots/Demo.scala layoutz-scala/pix/layoutz-demo-split.png
	python3 demos/shots/render.py --repl demos/shots/Demo.scala layoutz-scala/pix/layoutz-demo-repl.png
	python3 demos/shots/render.py --output-only demos/shots/Charts.scala layoutz-scala/pix/layoutz-charts.png
	python3 demos/shots/render.py --output-only demos/shots/AllCharts.scala layoutz-scala/pix/layoutz-charts-all.png
	python3 demos/shots/render.py --repl demos/shots/Demo.hs pix/layoutz-demo-repl.png
	python3 demos/shots/render.py --output-only demos/shots/Charts.hs pix/layoutz-charts.png
	python3 demos/shots/render.py --output-only demos/shots/AllCharts.hs pix/layoutz-charts-all.png
