# Runs the example programs. Flags (e.g. --regs 1) come from each file's ";; run:" line.
#   make examples                 run every example
#   make run EX=pc_if_then_else   run one example

EXAMPLES := $(basename $(notdir $(wildcard examples/*.asm)))
RUN = cabal run -v0 mini-project3 --

flags = $(shell sed -n 's/^;; run://p' examples/$(1).asm)

.PHONY: build examples run $(EXAMPLES)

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
