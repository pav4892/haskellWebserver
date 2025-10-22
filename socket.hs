import Network.Socket  -- Gives Access to socket functionality, using packet network, has to be installed
import Network.Mime (defaultMimeLookup)    -- Gives us defaultMimeLookup(): mimeType checks needed to return a proper Content-Type in the HTTP Response
import System.IO       -- Needed to work with the socket to read and write from to the handle(derived from socket), also needed for withFile I think
import qualified Data.ByteString.Char8 as BS  -- Need this for `bytestring`, has to be installed
import qualified Data.ByteString.Lazy as BL
import Data.Text (pack)
import Text.Regex.TDFA  -- Gives us the =~ regex functionality
import System.Directory        -- Needed for doesFileExist check
import Control.Concurrent (forkIO) -- For spawning new threads
import Control.Monad (forever)     -- For the 'forever' loop

acceptAndForkNewSocketsLoop :: Socket -> IO()
acceptAndForkNewSocketsLoop pSocket = forever $ do
  (conn, address) <- accept pSocket   -- Block code execution until a TCP connection is coming in

  -- I am pretty sure any code after this line will only be run once/when a connection is received
  --
  putStrLn "\n\n____________________________________________________\n"
  putStrLn $ "Connection Received from: " ++ (show address)

  forkIO (handleConnection conn)              -- Pretty typical process fork: fork and make that fork handle the connections as child-process

-- Below handleConnection function is better if it is an external because I need multi-connection handling and each new fork of the connection can just call this

handleConnection :: Socket -> IO()
handleConnection pConn = do

  handleSock <- socketToHandle pConn ReadWriteMode -- Turn socket into handle with read and write enabled

  -- requestText <- hGetLine handleSock            -- Can't use this because it stops on \n making it impossible to read multi-line request... Read whatever data was sent to the socket after the connection and save it in a var
  readRequest handleSock

  hClose handleSock    -- Close Socket once we're done
  

stringToInt :: String -> Integer
stringToInt s = read s

sendResponse :: String -> Handle -> IO()
sendResponse pHttpResponse pHandleSock = do
  hPutStrLn pHandleSock pHttpResponse
  putStrLn "----\n\n-- Response Sent: --\n"
  putStrLn pHttpResponse
  putStrLn "____________________________________________________"


http200 :: String -> Handle -> IO()
http200 pRequestPath pHandleSock = do                -- Pass the socket around everywhere we go because everthing interacts with it
    let finalRequestPath =                             -- Conditional variable assignment, using because it's kinda hard to reassign varibales in haskel I think but I wan the default web server behaviour of auto-correcting '/' to '/index.html'
          if pRequestPath == "/"                         -- REQUIRES 6 Space indentation ??? idk 
              then pRequestPath ++ "/index.html"
              else pRequestPath
    

    let fullFilePath = "/home/n0ne/Documents/DontDeleteImportantAllDataObsidian/studium/sem3/WEB/writingOwnWebServer/haskell/serve" ++ finalRequestPath

    fileExistsBool <- doesFileExist fullFilePath   -- doesFileExist returns a IO Bool but the if statement needs a Bool so we have to save it like that with the <- operator first before we can use it

    if fileExistsBool
      then do
        let fileMimeType = defaultMimeLookup (pack fullFilePath)      -- pack converts to byteSting which many haskell functions need as input or it is needed because we arer working with binary data...
        fileContent <- BL.readFile fullFilePath
        let header = BS.pack ("HTTP/1.1 200 OK\r\nContent-Type: " ++ (BS.unpack fileMimeType) ++ "\r\n\r\n")
        BL.hPutStr pHandleSock (BL.fromStrict header) 
        BL.hPutStr pHandleSock fileContent                        -- All that packing and unpacking needs to be done because if binary files are sent we can't just use the same functions that are only meant for text because everything will break
        putStrLn "----\n\n-- Response Sent: --\n"
        putStr "HTTP/1.1 200 OK\r\nContent-Type: "
        putStrLn (BS.unpack fileMimeType)
        BL.putStr fileContent
        putStrLn "____________________________________________________"
      else do
        if pRequestPath == "/teapot"
          then do
            http418 pHandleSock
          else do
            http404 pHandleSock

http404 :: Handle -> IO()
http404 pHandleSock = do                -- Pass the socket around everywhere we go because everthing interacts with it
  let httpResponse = "HTTP/1.1 404 Not Found\r\n\r\nThe requested file was not found on the server\r\n\r\n"
  sendResponse httpResponse pHandleSock
  
http418 :: Handle -> IO()
http418 pHandleSock = do                -- Pass the socket around everywhere we go because everthing interacts with it
  let httpResponse = "HTTP/1.1 418 I'm a teapot\r\n\r\n418 I'm a teapot"
  sendResponse httpResponse pHandleSock

http500 :: Handle -> IO()
http500 pHandleSock = do                -- Pass the socket around everywhere we go because everthing interacts with it
  let httpResponse = "HTTP/1.1 500 Internal Server Error\r\n\r\nYour client send an invalid/malformed request to the server"
  sendResponse httpResponse pHandleSock

readRequest :: Handle -> IO()
readRequest pHandleSock = do
  requestTextBinary <- BS.hGetSome pHandleSock 1048576 -- 2**20 is max size this server can handle, else it will just concat requests or crash not sure... Ideally loop through and do line by line parsing until \r\n\r\n
  let requestText = BS.unpack requestTextBinary
  httpParse requestText pHandleSock                       --This is the function call to my httpParse function

httpParse :: String -> Handle -> IO()                   -- Declares our httpParse function which will take in a string and produce a String
httpParse pRequestText pHandleSock = do                   -- pRequestText captures the String(Our HTTP request) we are passing to the httpParse function and makes it usable inside of the function
  putStrLn "\n-- Request Received: -- \n"           -- Normal print in haskell
  putStrLn pRequestText                       -- requestText should be an IO String because we got it from hGetLine and we now need to pass this to some function

  let requestLineList :: [String]             -- Declare a String Array, below is indented because it kinda is a function aswell or something, idk needs to be indented tho
      requestLineList = lines pRequestText    -- THIS NEEDS TO BE INDENTED EXACTLY 4 SPACES OR IT WON'T RUN: Get an array of Lines based on the string: Basicially Split the HTTP at \r\n Boundary

  -------- Start of Actual request parsing logic -----------

  if length requestLineList >= 2              -- Check if our HTTP request has at least 2 lines needed for GET and HOST
    then do
      if ((words (requestLineList !! 0) !! 0)) == "GET"  -- Is first word GET
        then do 
          if ((words (requestLineList !! 0) !! 1) =~ "^/[A-Za-z0-9._~!$&'()*+,;=:@%/-]*")  -- Valid path?
            then do 
              if ((words (requestLineList !! 0) !! 2)) == "HTTP/1.1" -- HTTP/1.1 is the only supported version
                then do 
                  if ((words (requestLineList !! 1) !! 0)) == "Host:"  
                    then do 
                      if ((words (requestLineList !! 1) !! 1)) =~ "([A-Za-z0-9.-]+|\\[[0-9A-Fa-f:.]+\\])(:[0-9]{1,5})?$"
                        then do
                          http200 (words (requestLineList !! 0) !! 1) pHandleSock 
                        else http500 pHandleSock
                    else http500 pHandleSock 
                else http500 pHandleSock
            else http500 pHandleSock
        else http500 pHandleSock
    else http500 pHandleSock

  ------------- End of Actual request parsing logic -----------


main :: IO ()          -- Means that the main function is a monad, this means that it goes against the purely functional thing of haskell because it will have side-effects(because sockets)
main = do              -- Start of main prgram

  let port = "80"

  sock <- socket AF_INET Stream 0   -- Create a Socket with default Stream type and Address family AF_INET(Host+Port or something)
  setSocketOption sock ReuseAddr 1  -- make socket immediately reusable - This is not multi-connection management but fixes a problem where you have to wait a few seconds after killing the socket and rerunning the program because the socket-binding persists for a while
  bind sock ( SockAddrInet (fromInteger (stringToInt port)) 0)    -- Bind socket to port 80 on all interfacess
  listen sock 30                     -- Enter passive listening mode with a maximum of 30 parallel pending connection. Basicailly wie Warteschlange in Richtung

  putStrLn $ "\n____________________________________________________\n\nServer is running on port " ++ port

  acceptAndForkNewSocketsLoop sock
