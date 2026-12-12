SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test bench conformance tz-data clean $(TESTS:%=run/%)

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

# TZ_SRC is a checkout of https://github.com/eggert/tz at the release the
# fixtures name; its own zic and zdump build them.
TZ_SRC ?=
TZ_FILES := africa antarctica asia australasia europe northamerica southamerica etcetera backward factory

tz-data:
	$(MAKE) -C $(TZ_SRC) zic zdump
	rm -rf build/tz && mkdir -p build/tz
	cd $(TZ_SRC) && ./zic -b fat -d $(abspath build/tz/fat) $(TZ_FILES) && ./zic -b slim -d $(abspath build/tz/slim) $(TZ_FILES)
	$(SCHEME) -q --script gen-zones.ss build/tz $(abspath $(TZ_SRC))/zdump tests/tz

clean:
	rm -rf build
