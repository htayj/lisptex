SHELL := bash
JOBS ?= 4
RUN := $(if $(IN_NIX_SHELL),,agent-job -- nix develop path:$(CURDIR) -c)

.PHONY: all build test gate diff lint

all: build

build:
	$(RUN) scripts/test/build.sh

test:
	$(RUN) env JOBS=$(JOBS) scripts/test/run-all.sh $(SYSTEMS)

gate:
	$(RUN) scripts/test/gate.sh

diff: build
	$(RUN) scripts/test/diff.sh $(ARGS)

lint:
	$(RUN) scripts/test/lint.sh $(PATHS)
