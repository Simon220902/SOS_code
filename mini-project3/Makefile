# Runs the example programs. Flags (e.g. --regs 1) come from each file's ";; run:" line.
#   make examples                 run every example
#   make check                    only show each example's ";; expect-..." results; fails if any fail
#   make run EX=pc_if_then_else   run one example (or EX=bugs/bug-loop-pc)

EXAMPLES := $(patsubst examples/%.asm,%,$(wildcard examples/*.asm examples/*/*.asm))
RUN = cabal run -v0 mini-project3 --

flags = $(shell sed -n 's/^;; run://p' examples/$(1).asm)

.PHONY: build examples check run $(EXAMPLES)

build:
	cabal build -v0

examples: build $(EXAMPLES)

$(EXAMPLES): build
	@echo "=== $@ $(call flags,$@)"
	@grep '^;; expect' examples/$@.asm || true
	@$(RUN) examples/$@.asm $(call flags,$@)
	@echo

run: build
	@$(RUN) examples/$(EX).asm $(call flags,$(EX))

check: build
	@status=0; for e in $(EXAMPLES); do \
	  out=$$($(RUN) examples/$$e.asm $$(sed -n 's/^;; run://p' examples/$$e.asm)) || status=1; \
	  echo "$$out" | grep -E '^(FAIL|checks:)' | sed "s|^|$$e: |"; \
	done; exit $$status
