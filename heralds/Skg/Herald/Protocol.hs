-- | How the server talks to a herald script: one s-expression a line
-- each way, on the script's standard input and output.
--
-- >  server: (init (sharedData ("NAME" "TEXT")...) (skgrepoLabels ("REPO" "LABEL" [foreign])...))
-- >  script: (schemes "default" "NAME"...)
-- >  server: (render "SCHEME" (outline ("VNID" "PARENT"|nil "METADATA")...) (draw "VNID"...))
-- >  script: (ask (QID QUESTION)...)          -- as many rounds as the heralds need
-- >  server: (answers (QID ANSWER)...)
-- >  script: (heralds ("VNID" HERALD (reads "GNID"...) [(color "#RRGGBB")])...)
--
-- The outline is the whole view, a parent before its children; the
-- script draws the headlines 'draw' names. A QUESTION is one of
-- 'Skg.Herald.Query', as '(containers "GNID")'; each round asks every
-- question the drawn headlines wait on, each once, and none the script
-- has asked before in this render. A HERALD is 'nil', for a headline
-- drawn as its metadata, or its runs of text, each '("TEXT" STYLE)',
-- STYLE a style's name or 'nil' for plain text. Its 'reads' are the
-- nodes it asked about, and the node it shows: a save that touches
-- none of them leaves the herald as it is. Its 'color', when the
-- script's coloring ('runSchemesColoring') gives the headline one, is
-- what its stars and title are drawn in. A headline whose herald
-- asks more than 'questionBudget' questions is drawn as "⋯" in the
-- style "stop"; one whose scheme fails is drawn as nil, the failure
-- written to standard error, which the server logs. '(schemes)' asks
-- again for the names. A request the script cannot answer gets
-- '(error "WHY")'.
module Skg.Herald.Protocol
  ( runSchemes
  , runSchemesColoring
  , Coloring
  , renderView
  , readLabels
  ) where

import Control.Exception (SomeException, evaluate, try)
import Data.IORef
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import System.IO
import Skg.Herald.Query
import Skg.Herald.Scheme
import Skg.Herald.Sexp
import Skg.Herald.Styled (Styled, runs)
import qualified Skg.Herald.Styled as S
import Skg.Herald.Tables
import Skg.Herald.Text
import Skg.Herald.View (Viewnode, node, outline, vnid)
import Skg.Herald.Color (Color, hexColor)

-- | How a headline's stars and title are colored, whatever the
-- scheme: 'Nothing' leaves the client's color for its level.
type Coloring = Viewnode -> Maybe Color

-- | Serve SCHEMES, by name, until the server closes the script's
-- input. The server's default scheme is the one named "default".
-- Headlines keep the colors of their levels.
runSchemes :: [(String, Scheme)] -> IO ()
runSchemes = runSchemesColoring (const Nothing)

-- | 'runSchemes', each headline drawn in the color COLORING gives it.
runSchemesColoring :: Coloring -> [(String, Scheme)] -> IO ()
runSchemesColoring coloring schemes = do
  hSetBuffering stdout LineBuffering
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  tablesRef <- newIORef Nothing
  let send sexp = putStrLn (renderSexp sexp)
      receive = do
        eof <- isEOF
        if eof then return Nothing else do
          line <- getLine
          return (either (const Nothing) Just (parseSexp line))
      loop = do
        eof <- isEOF
        if eof then return () else do
          line <- getLine
          answer <- respond coloring schemes tablesRef (askServer send receive) line
          send answer
          loop
  loop

-- | Send the server questions; read its answers.
askServer :: (Sexp -> IO ()) -> IO (Maybe Sexp) -> [(Int, Sexp)] -> IO (Map.Map Int Sexp)
askServer send receive questions = do
  send (List (Atom "ask" : [List [Atom (show qid), q] | (qid, q) <- questions]))
  reply <- receive
  return $ Map.fromList
    [ (qid, answer)
    | Just (List (Atom "answers" : items)) <- [reply]
    , List [Atom n, answer] <- items
    , [(qid, "")] <- [reads n] ]

-- | The answer to one line.
respond :: Coloring -> [(String, Scheme)] -> IORef (Maybe Tables)
        -> ([(Int, Sexp)] -> IO (Map.Map Int Sexp)) -> String -> IO Sexp
respond coloring schemes tablesRef askIt line = case parseSexp line of
  Left err -> return (failure ("unreadable request: " ++ err))
  Right request@(List (Atom "init" : _)) ->
    case tablesFrom (sharedFiles request) (readLabels request) of
      Left err -> return (failure err)
      Right tables -> do
        writeIORef tablesRef (Just tables)
        return schemeNames
  Right (List [Atom "schemes"]) -> return schemeNames
  Right request@(List (Atom "render" : Str name : _)) -> do
    found <- readIORef tablesRef
    case (found, lookup name schemes) of
      (Nothing, _) -> return (failure "render before init")
      (_, Nothing) -> return (failure ("no herald scheme named " ++ name))
      (Just tables, Just scheme) -> do
        drawn <- renderView askIt tables scheme (outlineRows request) (drawList request)
        colors <- colorsOf coloring tables (outlineRows request)
        return (List (Atom "heralds" : [ heraldSexp d (Map.lookup v colors)
                                       | d@(v, _, _) <- drawn ]))
  Right other -> return (failure ("unknown request: " ++ take 80 (renderSexp other)))
  where
    schemeNames = List (Atom "schemes" : map (Str . fst) schemes)

failure :: String -> Sexp
failure why = List [Atom "error", Str why]

outlineRows :: Sexp -> [(String, Maybe String, Sexp)]
outlineRows request =
  [ (v, parentOf p, either (const (List [Atom "skg"])) id (parseSexp m))
  | Just o <- [firstChildLabeled "outline" request]
  , List [Str v, p, Str m] <- children o ]
  where
    parentOf (Str p) = Just p
    parentOf _ = Nothing

drawList :: Sexp -> [String]
drawList request = [ v | Just d <- [firstChildLabeled "draw" request], Str v <- children d ]

heraldSexp :: (String, Maybe Styled, [String]) -> Maybe Color -> Sexp
heraldSexp (v, herald, readSet) color =
  List ([ Str v
        , case herald of
            Nothing -> Atom "nil"
            Just text' -> List [ List [Str t, maybe (Atom "nil") Atom style] | (t, style) <- runs text' ]
        , List (Atom "reads" : map Str readSet) ]
        ++ [ List [Atom "color", Str (hexColor c)] | Just c <- [color] ])

-- | Each headline's color, by its viewnode ID; a coloring that fails
-- on one leaves it uncolored, the failure written to standard error.
colorsOf :: Coloring -> Tables -> [(String, Maybe String, Sexp)] -> IO (Map.Map String Color)
colorsOf coloring tables rows = do
  found <- mapM one (outline tables rows)
  return (Map.fromList [ (v, c) | Just (v, c) <- found ])
  where
    one v = do
      result <- try (evaluate (fmap forceColor (coloring v)))
      case result of
        Left err -> do
          hPutStrLn stderr ("headline coloring failed on " ++ vnid v ++ ": "
                            ++ show (err :: SomeException))
          return Nothing
        Right color -> return (fmap (\c -> (vnid v, c)) color)
    forceColor c = length (hexColor c) `seq` c

-- | A drawn headline as it waits for answers.
data Pending = Pending
  { pVnid :: String
  , pQuery :: Query Herald
  , pAsked :: Int
  , pReads :: Set.Set String
  }

-- | Each of the DRAW headlines' heralds, and the nodes each read,
-- asking ASK the questions the scheme asks.
renderView :: ([(Int, Sexp)] -> IO (Map.Map Int Sexp)) -> Tables -> Scheme
           -> [(String, Maybe String, Sexp)] -> [String]
           -> IO [(String, Maybe Styled, [String])]
renderView askIt tables scheme rows draw = do
  let viewnodes = Map.fromList [ (vnid v, v) | v <- outline tables rows ]
      start v = Pending (vnid v) (scheme v) 0
                  (maybe Set.empty (Set.singleton . gnid) (node v))
      pending = [ start v | d <- draw, Just v <- [Map.lookup d viewnodes] ]
  results <- rounds Map.empty pending []
  let byVnid = Map.fromList [ (v, r) | r@(v, _, _) <- results ]
  return [ r | d <- draw, Just r <- [Map.lookup d byVnid] ]
  where
    rounds _ [] done = return done
    rounds cache waiting done = do
      stepped <- mapM stepOne waiting
      let finished = [ r | Left r <- stepped ]
          blocked = [ b | Right b <- stepped ]
          new = Set.toList (Set.fromList [ q | (_, qs, _) <- blocked, q <- qs
                                             , not (Map.member q cache) ])
      answered <- if null new then return Map.empty else do
        let numbered = zip [1 ..] new
        byQid <- askIt numbered
        return (Map.fromList [ (q, Map.findWithDefault (Atom "nil") qid byQid)
                             | (qid, q) <- numbered ])
      let cache' = Map.union cache answered
          continue (p, qs, k) = p { pQuery = k [Map.findWithDefault (Atom "nil") q cache' | q <- qs] }
      rounds cache' (map continue blocked) (done ++ finished)
    -- A headline's next step: its herald, or the questions it waits on.
    stepOne p = do
      result <- try (evaluate (forceStep (step (pQuery p))))
      case result of
        Left err -> do
          hPutStrLn stderr ("herald scheme failed on " ++ pVnid p ++ ": "
                            ++ show (err :: SomeException))
          return (Left (pVnid p, Nothing, Set.toList (pReads p)))
        Right (Finished herald) -> do
          drawn <- try (evaluate (forceStyled (renderHerald tables herald)))
          case drawn of
            Left err -> do
              hPutStrLn stderr ("herald scheme failed on " ++ pVnid p ++ ": "
                                ++ show (err :: SomeException))
              return (Left (pVnid p, Nothing, Set.toList (pReads p)))
            Right text' -> return (Left ( pVnid p, if null text' then Nothing else Just text'
                                        , Set.toList (pReads p) ))
        Right (Waiting qs k)
          | pAsked p + length qs > questionBudget ->
              return (Left (pVnid p, Just (S.styled "stop" "⋯"), Set.toList (pReads p)))
          | otherwise ->
              return (Right ( p { pAsked = pAsked p + length qs
                                , pReads = Set.union (pReads p)
                                             (Set.fromList (mapMaybe questionNode qs)) }
                            , qs, k ))

forceStep :: Step a -> Step a
forceStep s@(Waiting qs _) = length (show qs) `seq` s
forceStep s = s

forceStyled :: Styled -> Styled
forceStyled text' = length (show text') `seq` text'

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
