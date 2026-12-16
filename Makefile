SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:tests::$(OBJ)/tests:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test bench conformance zones compare tz-data test262-data clean $(TESTS:%=run/%)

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

conformance: build
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --compile-imported-libraries --optimize-level $(LEVEL) \
	  --program tests/conformance.sps

# Level 3 removes Chez's safety checks, so its figures show what they cost.
bench:
	$(CAP) $(SCHEME) -q --script bench/bench.ss $(SCHEME)

ZONEINFO ?= /usr/share/zoneinfo
ZDUMP ?= zdump
PYTHON ?= python3

zones: build
	mkdir -p build/zones
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --compile-imported-libraries --optimize-level $(LEVEL) \
	  --program tests/zones.sps $(ZONEINFO) $(ZDUMP) '$(PYTHON)' build/zones

GO ?= go

compare: build
	mkdir -p build/compare
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --compile-imported-libraries --optimize-level $(LEVEL) \
	  --program tests/compare.sps $(GO) build/compare

# TZ_SRC is a checkout of https://github.com/eggert/tz at the release the
# fixtures name; its own zic and zdump build them.
TZ_SRC ?=
TZ_FILES := africa antarctica asia australasia europe northamerica southamerica etcetera backward factory

tz-data:
	$(MAKE) -C $(TZ_SRC) zic zdump
	rm -rf build/tz && mkdir -p build/tz
	cd $(TZ_SRC) && ./zic -b fat -d $(abspath build/tz/fat) $(TZ_FILES) && ./zic -b slim -d $(abspath build/tz/slim) $(TZ_FILES)
	rm -f tests/tz/*.partial
	$(SCHEME) -q --script gen-zones.ss $(abspath build/tz) $(abspath $(TZ_SRC))/zdump tests/tz

# POLYFILL is polyfill/lib of https://github.com/tc39/proposal-temporal,
# TEST262 a checkout of https://github.com/tc39/test262, and ICU_TZ the
# ICU zone data (tzdata/icunew/RELEASE/44/le of
# https://github.com/unicode-org/icu-data) for the release tests/tz holds.
POLYFILL ?=
TEST262 ?=
ICU_TZ ?=

test262-data:
	ICU_TIMEZONE_FILES_DIR=$(ICU_TZ) node gen-test262.mjs $(POLYFILL) $(TEST262) tests/test262/calls.scm

clean:
	rm -rf build
