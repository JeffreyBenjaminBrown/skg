-- | How the server talks to a herald script: one s-expression a line
-- each way, on the script's standard input and output.
--
-- >  server: (init (sharedData ("NAME" "TEXT")...) (skgrepoLabels ("REPO" "LABEL" [foreign])...))
-- >  script: (schemes "default" "NAME"...)
-- >  server: (render "SCHEME" ("METADATA" CONTEXT...)...)
-- >  script: (heralds HERALD...)
--
-- A HERALD is 'nil', for a headline drawn as its metadata, or its runs
-- of text, each '("TEXT" STYLE)', STYLE a style's name or 'nil' for
-- plain text. A CONTEXT is 'pendingDetachment' or '(folderChange
-- processed)' or '(folderChange unprocessed)' ('Skg.Herald.Scheme').
-- '(schemes)' asks again for the names. A request the script cannot
-- answer gets '(error "WHY")'.
module Skg.Herald.Protocol
  ( runSchemes
  , respond
  , readLabels
  ) where

import Control.Exception (SomeException, evaluate, try)
import Data.IORef
import System.IO
import Skg.Herald.Scheme
import Skg.Herald.Sexp
import Skg.Herald.Styled
import Skg.Herald.Tables

-- | Serve SCHEMES, by name, until the server closes the script's
-- input. The server's default scheme is the one named "default".
runSchemes :: [(String, Scheme)] -> IO ()
runSchemes schemes = do
  hSetBuffering stdout LineBuffering
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  tables <- newIORef Nothing
  let loop = do
        eof <- isEOF
        if eof then return () else do
          line <- getLine
          answer <- respond schemes tables line
          putStrLn (renderSexp answer)
          loop
  loop

-- | The answer to one line.
respond :: [(String, Scheme)] -> IORef (Maybe Tables) -> String -> IO Sexp
respond schemes tablesRef line = case parseSexp line of
  Left err -> return (failure ("unreadable request: " ++ err))
  Right request@(List (Atom "init" : _)) ->
    case tablesFrom (sharedFiles request) (readLabels request) of
      Left err -> return (failure err)
      Right tables -> do
        writeIORef tablesRef (Just tables)
        return schemeNames
  Right (List [Atom "schemes"]) -> return schemeNames
  Right (List (Atom "render" : Str name : headlines)) -> do
    found <- readIORef tablesRef
    case (found, lookup name schemes) of
      (Nothing, _) -> return (failure "render before init")
      (_, Nothing) -> return (failure ("no herald scheme named " ++ name))
      (Just tables, Just scheme) -> do
        heralds <- mapM (draw scheme tables) headlines
        return (List (Atom "heralds" : heralds))
  Right other -> return (failure ("unknown request: " ++ take 80 (renderSexp other)))
  where
    schemeNames = List (Atom "schemes" : map (Str . fst) schemes)

failure :: String -> Sexp
failure why = List [Atom "error", Str why]

-- | One headline's herald. A scheme that fails on it draws none, and
-- says why on the script's standard error, which the server logs.
draw :: Scheme -> Tables -> Sexp -> IO Sexp
draw scheme tables (List (Str metadata : context)) =
  case parseSexp metadata of
    Left _ -> return (Atom "nil")
    Right sexp -> do
      result <- try (evaluate (force (scheme tables (Headline sexp (readContext context)))))
      case result of
        Left err -> do
          hPutStrLn stderr ("herald scheme failed on " ++ metadata ++ ": "
                            ++ show (err :: SomeException))
          return (Atom "nil")
        Right Nothing -> return (Atom "nil")
        Right (Just herald) -> return (List [ List [Str t, maybe (Atom "nil") Atom style]
                                            | (t, style) <- runs herald ])
  where
    force h = case h of
      Nothing -> Nothing
      Just text' -> length (show text') `seq` Just text'
draw _ _ _ = return (Atom "nil")

readContext :: [Sexp] -> Context
readContext = foldl add noContext
  where
    add c (Atom "pendingDetachment") = c { contextPendingDetachment = True }
    add c (List [Atom "folderChange", Atom "processed"]) = c { contextFolderChange = Just Processed }
    add c (List [Atom "folderChange", Atom "unprocessed"]) = c { contextFolderChange = Just Unprocessed }
    add c _ = c

sharedFiles :: Sexp -> [(String, String)]
sharedFiles request =
  [ (name, body)
  | Just shared <- [firstChildLabeled "sharedData" request]
  , List [Str name, Str body] <- children shared ]

-- | The skgrepo labels in a request, or in a '(skgrepoLabels ...)'
-- form itself.
readLabels :: Sexp -> [SkgrepoLabel]
readLabels sexp =
  [ SkgrepoLabel repo text' (Atom "foreign" `elem` rest)
  | form <- (if label sexp == Just "skgrepoLabels" then [sexp]
             else childrenLabeled "skgrepoLabels" sexp)
  , List (Str repo : Str text' : rest) <- children form ]
