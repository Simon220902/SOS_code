# Test targets for the SFI rewriter.
#
#   make                  build, then test every example
#   make test-all         rewrite and test every example in examples/
#   make test EX=fnv1a    rewrite and test one example (prints the full report)
#   make show EX=fnv1a    print the rewritten program
#   make fuzz             random programs through the rewriter
#   make trace EX=fnv1a INIT=fail.txt
#                         replay a failing initial state on original and rewritten
#   make clean            remove generated files
#   make distclean        also remove the cabal build (dist-newstyle/)
#
# Knobs: N (initial states per program), SEED, PROGRAMS (fuzz), INPUTS,
#        GUARD (conditional|bitmask|in-place), VA (none|va|guardzone).

N        ?= 1000
SEED     ?= 1
PROGRAMS ?= 500
INPUTS   ?= examples/inputs.txt
OUT      ?= out
# FOR THE MODE SWITCH
GUARD    ?= conditional
VA       ?= none

EXAMPLES := $(basename $(notdir $(wildcard examples/*.asm)))

# FOR THE MODE SWITCH
RW  = $(shell cabal -v0 list-bin sfi-rewrite) $(GUARD) $(VA)
# FOR THE GUARD ZONE EXTENSION
# Only the rewritten program runs with guard zones, and only for VA=guardzone.
# GZ  = $(if $(filter guardzone,$(VA)),--guard-zones)
# FOR THE IN-PLACE SANDBOX EXTENSION
# in-place leaves r10 accesses unchecked: r10+off lands in the region or a guard zone.
GZ  = $(if $(filter guardzone,$(VA))$(filter in-place,$(GUARD)),--guard-zones)
KIT = $(shell cabal -v0 list-bin sfi-kit)

.PHONY: all build test-all test show check-all fuzz trace clean distclean require-ex  bench bench-report

all: test-all

build:
	@cabal -v0 build

$(OUT):
	@mkdir -p $(OUT)

require-ex:
	@test -n "$(EX)" || { echo "usage: make $(MAKECMDGOALS) EX=<example name>"; exit 2; }

# Rewrite and test every example; one summary line each, non-zero exit on any failure.
# FOR THE GUARD ZONE EXTENSION: $(GZ) added to the $(KIT) test line below.
test-all: build | $(OUT)
	@failed=0; \
	for ex in $(EXAMPLES); do \
	  if ! $(RW) examples/$$ex.asm $(OUT)/$$ex.asm 2>$(OUT)/$$ex.err; then \
	    printf '%-14s REWRITER FAILED: %s\n' $$ex "$$(head -c 200 $(OUT)/$$ex.err)"; \
	    failed=$$((failed+1)); continue; \
	  fi; \
	  $(KIT) test $(GZ) -n $(N) --seed $(SEED) --inputs $(INPUTS) examples/$$ex.asm $(OUT)/$$ex.asm > $(OUT)/$$ex.log; \
	  status=$$?; \
	  res=$$(grep -E 'passed' $(OUT)/$$ex.log | sed 's/^ *//'); \
	  ovh=$$(grep -E 'overhead' $(OUT)/$$ex.log | sed 's/^ *overhead: //'); \
	  if [ $$status -eq 0 ]; then mark=ok; else mark=FAIL; failed=$$((failed+1)); fi; \
	  printf '%-14s %-4s  %s\n%-14s       %s\n' $$ex $$mark "$$res" "" "$$ovh"; \
	done; \
	echo; \
	if [ $$failed -eq 0 ]; then echo "all $(words $(EXAMPLES)) examples pass"; \
	else echo "$$failed example(s) FAILED; see $(OUT)/<name>.log"; exit 1; fi

# Rewrite and test a single example with the full report.
test: build require-ex | $(OUT)
	@$(RW) examples/$(EX).asm $(OUT)/$(EX).asm
# FOR THE GUARD ZONE EXTENSION
	@$(KIT) test $(GZ) -n $(N) --seed $(SEED) --inputs $(INPUTS) examples/$(EX).asm $(OUT)/$(EX).asm

show: build require-ex | $(OUT)
	@$(RW) examples/$(EX).asm $(OUT)/$(EX).asm
	@$(KIT) print $(OUT)/$(EX).asm

# Requirement (0) only: every rewritten example is a well-formed output program.
check-all: build | $(OUT)
	@for ex in $(EXAMPLES); do \
	  $(RW) examples/$$ex.asm $(OUT)/$$ex.asm && $(KIT) check --output $(OUT)/$$ex.asm | head -1; \
	done

fuzz: build
# FOR THE MODE SWITCH AND GUARD ZONE EXTENSION
	@$(KIT) fuzz $(GZ) --programs $(PROGRAMS) --seed $(SEED) --inputs $(INPUTS) --rewriter "$(RW)"

# Replay one initial state (saved from a failing test) on both programs.
trace: build require-ex | $(OUT)
	@test -n "$(INIT)" || { echo "usage: make trace EX=<example> INIT=<state file>"; exit 2; }
	@$(RW) examples/$(EX).asm $(OUT)/$(EX).asm
	@echo "=== original: examples/$(EX).asm"
	@$(KIT) run --trace --init $(INIT) examples/$(EX).asm
	@echo
	@echo "=== rewritten: $(OUT)/$(EX).asm"
# FOR THE GUARD ZONE EXTENSION
	@$(KIT) run $(GZ) --trace --init $(INIT) $(OUT)/$(EX).asm

clean:
	rm -rf $(OUT) fuzz-out out.asm bench/results bench/__pycache__

# Also the cabal build; the next build recompiles everything and fetches ebpf-tools again.
distclean: clean
	cabal clean

# Measurements for the report: every technique (baseline, value analysis, address mask,
# in-place sandboxing) on the examples, examplesAiGenerated and fuzz programs; then
# LaTeX tables and figures.
# Options go to bench/collect.py, e.g.  make bench BENCH="--programs 500"
bench:
	python3 bench/collect.py $(BENCH)
	python3 bench/report.py --pdf

bench-report:
	python3 bench/report.py --pdf
