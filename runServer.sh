sudo fuser -k 80/tcp
cabal clean
cabal build
sudo ./dist-newstyle/build/x86_64-linux/ghc-9.6.6/webserver-haskell-0.1.0.0/x/webserver-haskell/build/webserver-haskell/webserver-haskell  # We need to run the web server with sudo because we want to bind to port 80 which is system-reserved
rm -f socket.o socket.hi

#Old way below, works but there are some problems with managing packages that way and it kinda sucks aswell

#ghc -fforce-recomp socket.hs && ./socket
