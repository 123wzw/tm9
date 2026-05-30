.PHONY: all build-haskell build-go test clean install demo

all: build-haskell build-go

build-haskell:
	@echo "Building Haskell core..."
	cd haskell && stack build

build-go:
	@echo "Building Go CLI..."
	cd go && go build -o ucm ./cmd/ucm

install-haskell:
	@echo "Installing Haskell core..."
	cd haskell && stack install

test:
	@echo "Running tests..."
	cd haskell && stack test

demo:
	@echo "Running demo..."
	@echo "Make sure ucm and ucm-core are in PATH"
	cd go/examples && powershell -ExecutionPolicy Bypass -File demo.ps1

clean:
	@echo "Cleaning..."
	cd haskell && stack clean
	cd go && rm -f ucm ucm.exe

help:
	@echo "Available targets:"
	@echo "  all          - Build Haskell core and Go CLI"
	@echo "  build-haskell - Build Haskell core only"
	@echo "  build-go     - Build Go CLI only"
	@echo "  install-haskell - Install Haskell core to ~/.local/bin"
	@echo "  test         - Run tests"
	@echo "  demo         - Run the demo script"
	@echo "  clean        - Clean build artifacts"
