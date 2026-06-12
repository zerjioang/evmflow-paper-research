BINARY     := cfg-ground-truth
MODULE     := github.com/evmflow-security/etherscan-go
BUILD_DIR  := dist
GO         := go
GOFLAGS    := -trimpath
LDFLAGS    := -s -w

GIT_COMMIT := $(shell git rev-parse --short HEAD 2>/dev/null || echo unknown)
BUILD_TIME := $(shell date -u +%Y-%m-%dT%H:%M:%SZ)

.PHONY: all build clean test vet lint fmt tidy install run-import run-analyze run-status help

all: vet test build

## build: compile binary to dist/
build:
	@mkdir -p $(BUILD_DIR)
	$(GO) build $(GOFLAGS) -ldflags "$(LDFLAGS)" -o $(BUILD_DIR)/$(BINARY) .

## install: install binary to GOPATH/bin
install:
	$(GO) install $(GOFLAGS) -ldflags "$(LDFLAGS)" .

## test: run all tests
test:
	$(GO) test ./...

## test-verbose: run tests with verbose output
test-verbose:
	$(GO) test -v ./...

## test-race: run tests with race detector
test-race:
	$(GO) test -race ./...

## vet: run go vet
vet:
	$(GO) vet ./...

## lint: run staticcheck (install: go install honnef.co/go/tools/cmd/staticcheck@latest)
lint:
	staticcheck ./...

## fmt: format all Go source files
fmt:
	$(GO) fmt ./...

## tidy: tidy and verify go.mod
tidy:
	$(GO) mod tidy
	$(GO) mod verify

## clean: remove build artifacts
clean:
	rm -rf $(BUILD_DIR)

## run-import: import contracts from local .sol directory (requires LOCAL_DIR and CHAIN env vars)
run-import: build
	./$(BUILD_DIR)/$(BINARY) sync \
		--local-dir "$${LOCAL_DIR}" \
		--chain "$${CHAIN:-local}" \
		--data-dir "$${DATA_DIR:-data}"

## run-analyze: run full CFG analysis pipeline (requires CHAIN env var)
run-analyze: build
	./$(BUILD_DIR)/$(BINARY) analyze \
		--phase all \
		--chain "$${CHAIN:-local}" \
		--data-dir "$${DATA_DIR:-data}"

## run-status: show analysis pipeline status
run-status: build
	./$(BUILD_DIR)/$(BINARY) status --all \
		--data-dir "$${DATA_DIR:-data}"

## help: show this help
help:
	@grep -E '^## ' Makefile | sed 's/## /  /'
