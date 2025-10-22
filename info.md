# General

Haskell ist implicitly typed and a functional(declarative) programming language. With the do stuff etc you can make it imperative kinda
It has clear seperation between pure and impure functions etc, for example marking functions/types with side-effects as IO String instead of String

# Building and running Haskell code

- Haskell files have the extension .hs
- You need a haskell compiler like `ghc` available via `sudo apt install ghc`
- For Package installation you need a package manager like `cabal` available throguh `sudo apt install cabal-install`

# Add packages

add to the build-depends file in the .cabal file



Run: cabal build

# Debugging

printf "GET / HTTP/2.0\r\nHost: 192.168.178.21:6789" | nc 192.168.178.21 6789

curl 192.168.178.21:6789

Burp/Caido



    • Couldn't match expected type ‘Bool’ with actual type ‘IO Bool’

