.PHONY: all build build-sdl build-strict test demo clean RPN SF-RPN Toys HelloWorld Elevator Clock

all: build test

build:
	cabal build all

build-sdl:
	cabal build all -fsdl-examples

build-strict:
	cabal build all -fsdl-examples --ghc-options="-Werror"

test:
	cabal test --test-show-details=direct

demo:
	cabal run afsm-v2-demo

clean:
	cabal clean

RPN:
	ghci -isrc examples/SM/RPN.hs

SF-RPN:
	ghci -isrc examples/SF/RPN.hs

Toys:
	ghci -isrc examples/SM/Toys.hs

HelloWorld:
	ghci -isrc examples/SM/HelloWorld.hs

Elevator:
	ghci -isrc examples/SM/Elevator.hs

Clock:
	cabal build afsm-clock -fsdl-examples
