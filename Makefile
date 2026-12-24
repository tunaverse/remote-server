SCHEME ?= scheme
CAP ?=
PODMAN ?= podman
IMAGE ?= localhost/tuna-remote-server-build
LIBRARIES := build/libraries
OBJ := build/obj
LIBDIRS := $(LIBRARIES)/chez-cbor/src::$(OBJ)/chez-cbor:$(LIBRARIES)/chez-net/src::$(OBJ)/chez-net:$(LIBRARIES)/chez-host/src::$(OBJ)/chez-host:$(LIBRARIES)/chez-process/src::$(OBJ)/chez-process:$(LIBRARIES)/chez-test/src::$(OBJ)/chez-test
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps image server build test test-server clean $(TESTS:%=run/%)

deps:
	@mkdir -p $(LIBRARIES)
	@while read -r name url commit; do \
	  d=$(LIBRARIES)/$$name; \
	  if [ -d $$d/.git ] && [ "$$(git -C $$d rev-parse HEAD)" = "$$commit" ]; then continue; fi; \
	  rm -rf $$d && git init -q $$d && git -C $$d fetch -q --depth 1 $$url $$commit && git -C $$d checkout -q FETCH_HEAD || exit 1; \
	done < libraries.txt
	$(MAKE) -C $(LIBRARIES)/chez-net layout LAYOUT=src/net/build/net/layout.ss
	$(MAKE) -C $(LIBRARIES)/chez-host layout LAYOUT=src/build/host/layout.ss
	$(MAKE) -C $(LIBRARIES)/chez-process OBJ=. src/process/libchez-process.so

image:
	$(PODMAN) build -t $(IMAGE) .

server: deps image
	$(PODMAN) run --rm -v $(CURDIR):/source:ro -v $(CURDIR)/$(LIBRARIES):/libraries-in:ro -v $(CURDIR)/build:/out $(IMAGE) \
	  sh -c 'sh /source/program/build.sh && cp /build/tuna-remote-server /out/tuna-remote-server'
	ls -l build/tuna-remote-server
	sha256sum build/tuna-remote-server

build: deps
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --script build.ss

test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	SCHEME=$(SCHEME) $(CAP) $(SCHEME) --libdirs 'src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib:$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

# Not part of test: the program is for Linux on x86-64 alone.
test-server: build
	$(CAP) timeout 120 $(SCHEME) --libdirs 'src::$(OBJ)/src:$(LIBDIRS)' --script tests/program.ss build/tuna-remote-server

clean:
	rm -rf build
