SCHEME ?= scheme
CAP ?=
IMAGE ?= localhost/tuna-remote-server-build
CBOR_DIR ?= ../chez-cbor
HOST_DIR ?= ../chez-host
NET_DIR ?= ../chez-net

TEST_DIR ?= ../chez-test
OBJ := build/obj
DEPENDENCIES := $(TEST_DIR)/build/obj/src:$(CBOR_DIR)/build/obj/src:$(NET_DIR)/src::$(NET_DIR)/build/obj/src
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: image server build test clean $(TESTS:%=run/%)

image:
	podman build -t $(IMAGE) .

# Its name is its SHA-256, by which Tuna knows it at both ends.
server:
	rm -rf build/libraries && mkdir -p build/libraries
	cp -rL $(CBOR_DIR) build/libraries/chez-cbor
	cp -rL $(HOST_DIR) build/libraries/chez-host
	cp -rL $(NET_DIR) build/libraries/chez-net
	podman run --rm -v $(CURDIR):/source:ro -v $(CURDIR)/build/libraries:/libraries-in:ro -v $(CURDIR)/build:/out $(IMAGE) \
	  sh -c 'sh /source/program/build.sh && cp /build/tuna-remote-server /out/tuna-remote-server'
	cp build/tuna-remote-server build/$$(sha256sum < build/tuna-remote-server | cut -c1-64)
	ls -l build/tuna-remote-server

build:
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss

test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs 'src::$(OBJ)/src:$(DEPENDENCIES)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

clean:
	rm -rf build
