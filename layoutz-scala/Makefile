.PHONY: compile test test-jvm test-js test-native publish-local bundle clean fmt fmt-check repl repl2 examples list-examples bench

VERSION := 0.8.0
BUNDLE_DIR := bundles
GPG_KEY := F36FE8EEBD829E6CF1A5ADB6246482D1268EDC6E

# Compile all versions (JVM + JS + Native)
compile:
	./mill layoutz.__.compile

repl:
	./mill -i layoutz.jvm[3.3.7].console

repl2:
	./mill -i layoutz.jvm[2.13.11].console

test: test-jvm test-js test-native

test-jvm:
	./mill layoutz.jvm.__.test

test-js:
	./mill layoutz.js.__.test

test-native:
	./mill layoutz.native.__.test

publish-local:
	./mill layoutz.__.publishLocal

fmt:
	./mill mill.scalalib.scalafmt/

fmt-check:
	./mill mill.scalalib.scalafmt/ --check

clean:
	./mill clean
	rm -rf $(BUNDLE_DIR)

bundle:
	@echo "Building publish artifacts..."
	@./mill show layoutz.__.publishArtifacts > /dev/null
	@rm -rf $(BUNDLE_DIR) && mkdir -p $(BUNDLE_DIR)/xyz/matthieucourt
	@for platform in jvm js native; do \
		for scalaVer in 2.13.11 3.3.7; do \
			artifactId=$$(./mill show layoutz.$$platform[$$scalaVer].artifactId 2>/dev/null | tr -d '"'); \
			dir=$(BUNDLE_DIR)/xyz/matthieucourt/$$artifactId/$(VERSION); \
			mkdir -p $$dir; \
			cp out/layoutz/$$platform/$$scalaVer/pom.dest/*.pom $$dir/$$artifactId-$(VERSION).pom; \
			cp out/layoutz/$$platform/$$scalaVer/jar.dest/out.jar $$dir/$$artifactId-$(VERSION).jar; \
			cp out/layoutz/$$platform/$$scalaVer/sourceJar.dest/out.jar $$dir/$$artifactId-$(VERSION)-sources.jar; \
			cp out/layoutz/$$platform/$$scalaVer/docJar.dest/out.jar $$dir/$$artifactId-$(VERSION)-javadoc.jar; \
			for f in $$dir/*; do \
				md5sum $$f | cut -d' ' -f1 > $$f.md5; \
				sha1sum $$f | cut -d' ' -f1 > $$f.sha1; \
				gpg --batch --yes -ab -u $(GPG_KEY) $$f; \
			done; \
			echo "Packaged $$artifactId"; \
		done; \
	done
	@cd $(BUNDLE_DIR) && zip -r layoutz-$(VERSION)-bundle.zip xyz
	@rm -rf $(BUNDLE_DIR)/xyz
	@echo "\nBundle ready: $(BUNDLE_DIR)/layoutz-$(VERSION)-bundle.zip"

EXAMPLES_DEP := xyz.matthieucourt::layoutz:$(VERSION)
examples: publish-local
	@fail=0; \
	for f in examples/*.scala; do \
		printf "Checking %s ... " "$$f"; \
		if scala-cli compile "$$f" --dep $(EXAMPLES_DEP) -S 3.3.7 >/tmp/layoutz-ex.log 2>&1; then \
			echo "ok"; \
		else \
			echo "FAILED"; cat /tmp/layoutz-ex.log; fail=1; \
		fi; \
	done; \
	if [ $$fail -ne 0 ]; then echo "Some examples failed to compile."; exit 1; fi; \
	echo "All examples compiled."

run-%:
	./mill -i examples.$*.run

list-examples:
	@./mill resolve 'examples[_]' 2>/dev/null | sed -n 's/^examples\.//p'

GO ?= $(or $(shell ls $(HOME)/sdk/go*/bin/go 2>/dev/null | sort -V | tail -n 1),go)
CARGO ?= cargo
JAVA ?= $(shell command -v java)
BENCH_BIN := $(CURDIR)/out/bench-bin
RIVALS := $(CURDIR)/../layoutz-hs/bench

bench:
	@mkdir -p $(BENCH_BIN); \
	./mill bench.dashboard.jvm.assembly + bench.jline.assembly + bench.harness.compile || exit 1; \
	for p in dashboard/jvm:layoutz jline:jline; do \
		printf '#!/bin/sh\nexec $(JAVA) -jar %s "$$@"\n' "$(CURDIR)/out/bench/$${p%%:*}/assembly.dest/out.jar" > $(BENCH_BIN)/$${p#*:}-dashboard; \
		chmod +x $(BENCH_BIN)/$${p#*:}-dashboard; \
	done; \
	others="--layoutz $(BENCH_BIN)/layoutz-dashboard"; \
	if ./mill bench.dashboard.native.nativeLink; then \
		others="$$others --layoutz-native $(CURDIR)/out/bench/dashboard/native/nativeLink.dest/out"; \
	else echo "Could not link bench/dashboard for Scala Native, leaving it out."; fi; \
	others="$$others --jline $(BENCH_BIN)/jline-dashboard"; \
	if (cd $(RIVALS)/bubbletea && $(GO) build -o $(BENCH_BIN)/bubbletea-dashboard .); then \
		others="$$others --bubbletea $(BENCH_BIN)/bubbletea-dashboard"; \
	else echo "Could not build $(RIVALS)/bubbletea, leaving Bubble Tea out."; fi; \
	if (cd $(RIVALS)/ratatui && $(CARGO) build -q --release && cp target/release/ratatui-dashboard $(BENCH_BIN)/ratatui-dashboard); then \
		others="$$others --ratatui $(BENCH_BIN)/ratatui-dashboard"; \
	else echo "Could not build $(RIVALS)/ratatui, leaving ratatui out."; fi; \
	./mill -i bench.harness.run $$others --out $(CURDIR)/bench
