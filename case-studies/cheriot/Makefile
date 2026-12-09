# Translates the CHERIoT core (cheriot-sail) to µSail.
#
#   gmake -C case-studies/cheriot CHERIOT_SAIL_DIR=/path/to/cheriot-sail          # translate
#   gmake -C case-studies/cheriot CHERIOT_SAIL_DIR=/path/to/cheriot-sail rocq     # and compile with coqc
#
# Uses this checkout's plugin through bin/sail-local, so run `dune build` first.
# Everything is written to OUTPUT (default output/): base.v, machine.v, log.txt and
# sources.txt (the Sail files, in order, for make cheriot-compare).
# What is translated is set by configuration.sexp alone (README.md).

.DEFAULT_GOAL := translate
.PHONY: translate rocq clean

SAIL ?= $(abspath ../../bin/sail-local)
OUTPUT ?= output
INPUTS := configuration.sexp base.template.v machine.template.v

# The cheriot-sail commit the case study was checked with; another commit gives a warning.
PINNED_COMMIT := 518813e

# Expanded only when a recipe needs it, so that clean works without it; empty counts as unset.
CHERIOT = $(if $(strip $(CHERIOT_SAIL_DIR)),$(abspath $(CHERIOT_SAIL_DIR)),$(error set CHERIOT_SAIL_DIR to a cheriot-sail checkout, with its sail-riscv submodule))

# The model's sources: SAIL_SRCS of cheriot-sail's Makefile (printed by printvar.mak),
# then sail-riscv's main.sail, as cheriot-sail builds its emulator.
SOURCES = $(addprefix $(CHERIOT)/,$(shell $(MAKE) -s --no-print-directory -C $(CHERIOT) \
              -f $(abspath printvar.mak) -f Makefile SAIL=sail print-SAIL_SRCS)) \
          $(CHERIOT)/sail-riscv/model/main.sail

# sail reads the configuration and templates from the current directory and
# writes base.v and machine.v there.
translate: $(INPUTS)
	@commit=$$(git -C $(CHERIOT) rev-parse --short=7 HEAD); \
	  test "$$commit" = "$(PINNED_COMMIT)" \
	  || echo "warning: cheriot-sail is at $$commit, the case study was checked with $(PINNED_COMMIT)" >&2
	mkdir -p $(OUTPUT)
	cp $(INPUTS) $(OUTPUT)/
	printf '%s\n' $(SOURCES) > $(OUTPUT)/sources.txt
	cd $(OUTPUT) && $(SAIL) --katamaran --katamaran-config configuration.sexp \
	    $$(cat sources.txt) > log.txt 2>&1 \
	  || { tail -30 log.txt; exit 1; }

rocq: translate
	cd $(OUTPUT) && coqc base.v && coqc machine.v

clean:
	rm -rf $(OUTPUT)
