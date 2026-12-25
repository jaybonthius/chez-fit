SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
DIR ?=
PYTHON ?= python3
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:tests::$(OBJ)/tests:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test differential bench tables clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss $(LEVEL) $(OBJ)

# chez-test reports a failure on standard error and still exits 0, so a test
# file that writes there fails.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

# Compares every message of the FIT files under DIR with what muktihari/fit
# (needs Go) and fitdecode (PYTHON needs it installed) read from them.
differential: build
	cd tests/reference && go build -o ../../build/reference .
	find '$(DIR)' -iname '*.fit' -print0 | sort -z | xargs -0 ./build/reference \
	  | $(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --program tests/differential.sps
	find '$(DIR)' -iname '*.fit' -print0 | sort -z \
	  | xargs -0 $(PYTHON) -W ignore tests/reference/fitdecode_dump.py \
	  | $(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --program tests/differential.sps

# Level 3 removes Chez's safety checks, so its figures show what they cost.
bench:
	cd bench/reference && go build -o ../../build/bench-reference .
	$(CAP) $(SCHEME) -q --script bench/measure.ss 2 '$(DIR)'/*.fit
	$(CAP) $(SCHEME) -q --script bench/measure.ss 3 '$(DIR)'/*.fit
	$(CAP) ./build/bench-reference '$(DIR)'/*.fit
	$(CAP) $(PYTHON) -W ignore bench/fitdecode_bench.py '$(DIR)'/*.fit

tables:
	cd gen && go run . > ../src/fit/tables.sls

clean:
	rm -rf build
