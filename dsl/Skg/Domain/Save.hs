-- | PROPOSAL, not wired to the server.
--
-- PARSING $ SAVE INSTRUCTIONS: what a saved buffer asks the graph to
-- become.
--
-- Three layers, run in this order ('savePlan'):
--
-- 1. EMISSIONS ('bufferReadBack'): each headline, in its context, says what
--    it asks for: its own text, its requests ('emissionsAt'); and each
--    position that reads back says what its claiming children are, by
--    its 'Skg.Domain.Grammar.readBack' ('positionReadBack'). The whole
--    is a fold of the buffer: the read-back of a buffer is the '<>' of
--    what each headline reads back as, so it is a catamorphism
--    (@cata@) over the tree, though since each headline's emission
--    depends only on the headline in context, a plain 'foldMap' over
--    'everyHeadline' says it.
--
-- 2. INFERENCES ('infer'): what the buffer implies but does not say.
--    Removing a child from an owned note that has follow partners
--    means the note now HIDES it from them; placing a child under a
--    followee as such means the followee CONTAINS it; deleting a
--    member from the flock folder HIDES it. These are the server's
--    "visibility resolution" (eight steps) and its foreign-note
--    policy. Each is a function from the plan so far (and the graph)
--    to more instructions, written as the catalog's set comprehension.
--
-- 3. COMPLETION ('complete'): what the save leaves as it was. A field
--    the buffer has no opinion on keeps the graph's (S1); members the
--    skgrepo restriction hid keep their places among the members the
--    buffer shows (the "weave", S2); each membership's skgrepo is the
--    one asked for, else the one it had, else the default (S4).
--
-- The user's half, per Jeff's note "I want (advanced) users to be able
-- to ... redefine how a buffer turns into save instructions": layer 1
-- is entirely the grammar's, so a new folder kind reads back by its
-- declaration; layer 2 is a list of named inferences ('inferences')
-- a user may extend or reorder; layer 3 is the engine's.
module Skg.Domain.Save
  ( -- * The plan of a save
    savePlan
  , bufferReadBack
  , infer
  , complete
    -- * Layer 1: emissions
  , emissionsAt
  , positionReadBack
  , readsBackAs
    -- * Layer 2: inferences, in the order the server runs them
  , Inference (..)
  , inferences
  , conflictingVisibility
  , hidesFromRemovedContent
  , placedUnderAMemberAsSuch
  , followeeVisibility
  , followerVisibility
  , deletedFromTheFlockFolder
  , hiddenOutsideEdited
  , mirroredContentGestures
  , foreignEditsBecomeFollows
    -- * Layer 3: completion
  , weave
  , relRepoOf
  , unchangedDropped
    -- * Warnings
  , orphans
  ) where

import Data.List (nub, (\\))
import Data.Maybe (fromMaybe, mapMaybe)
import Skg.Core.Buffer
import Skg.Core.Graph
import Skg.Core.Instruction
import Skg.Domain.Grammar

-- | A buffer's save plan, given the baseline it was drawn from.
savePlan :: Buffer -> Buffer -> Q Plan
savePlan saved baseline = do
  let emitted = bufferReadBack saved
  inferred <- infer baseline emitted
  complete (emitted <> inferred)

--------------------------------------------------------------------------
-- Layer 1. Emissions.

-- | Everything the buffer says, headline by headline.
bufferReadBack :: Buffer -> Plan
bufferReadBack = foldMap (\c -> Plan (emissionsAt c) <> positionReadBack c) . everyHeadline

-- | What one headline asks for, by itself (catalog E, E1-E6, E11,
-- E19-E24). Its membership in its parent is not here: that is its
-- parent position's read-back.
emissionsAt :: InContext -> [Instruction]
emissionsAt c = case kind m of
  Occurrence
    | writeProtected m -> []                                      -- E15
    | memberAsSuch c -> [ownText | ownedHome]                     -- E11 (E12 is a refusal)
    | DeleteReq `elem` editRequests m -> [Delete g]               -- E3
    | otherwise -> ownText : creation ++ concatMap request (editRequests m)  -- E1, E4-E6, E19
  Ghost -> [RestoreNode g | RestoreNodeReq `elem` editRequests m]  -- E22
  _ -> []                                                         -- E16-E18
  where
    m = meta (here c)
    g = newOrOwnId c
    ownText = Text g (Just (headlineTitle (here c))) (Just (headlineBody (here c)))
    ownedHome = True   -- E11 needs 'owned (nodeRepo v)': a question, so a refusal decides it
    -- E19: a headline with no ID is a new note, homed where its
    -- nearest occurrence above is homed (S7), unless it says otherwise.
    creation = [ Create g r | standsFor m == Nothing, Just r <- [homeOf c] ]
    request r = case r of
      MergeReq acquiree -> [Merge g acquiree]                                   -- E4
      SetFlagReq f b -> [SetFlag g f b]                                         -- E5
      StripAttributionReq -> [StripAttribution g]                               -- E6
      RestoreRelReq -> case ancestors c of                                      -- E23
        (p : _) | Just pg <- standsFor (meta p) -> [RestoreRel pg (ListOf Contains) g]
        _ -> []
      ProcessedReq xs -> [MarkProcessed g xs True]                              -- E24
      UnprocessedReq xs -> [MarkProcessed g xs False]
      _ -> []

-- | What a headline's position reads its claiming children back as
-- (E2, E7, E8, E10), by the grammar's 'readBack'. This is where the
-- grammar becomes a parser: no position-specific code.
positionReadBack :: InContext -> Plan
positionReadBack c = case positionFor c of
  Nothing -> mempty
  Just p | not (ownerEditable c) || contentInPart (meta (here c)) -> mempty
         | otherwise -> Plan $ case readBack' p of
    ReadsAs role -> [Members owner role (membersOf role)] ++ shown role
    ReadsAsSubset role -> [Shown owner role (map fst (membersOf role))]          -- E10; EI6 reads it
    ReadsAsSuch -> [Shown owner (ListOf Contains) visible]                      -- E13: what a member as such shows
    ReadsGestures -> [Shown owner MirroredContentShown visible]                 -- for EI7, EI8
    ReadsNothing -> []
  where
    readBack' = Skg.Domain.Grammar.readBack
    owner = fromMaybe "" (ownerGnid c)
    claimingKids = [ k | k <- children c, claims k, DeleteReq `notElem` editRequests (meta k) ]
    membersOf AliasList = nub [ (headlineTitle k, Nothing) | k <- claimingKids, kind (meta k) == AliasMember ]  -- E7
    membersOf _ = nubByFst [ (readsBackAs k, relRepoRequest (meta k)) | k <- claimingKids, isGnidBearing k || isNew k ]
    isNew k = kind (meta k) == Occurrence && standsFor (meta k) == Nothing
    shown role@(ListOf Follows) =                                                -- E9, for EI5
      [Shown owner role [ g | k <- children c, isGnidBearing k, DeleteReq `notElem` editRequests (meta k)
                            , Just g <- [standsFor (meta k)] ]]
    shown _ = []
    visible = [ readsBackAs k | k <- claimingKids, isGnidBearing k || isNew k ]
    -- Each ID once, the first kept (E8: "first wins").
    nubByFst = foldl (\acc x -> if fst x `elem` map fst acc then acc else acc ++ [x]) []

-- | A headline's ID; for one the user typed, which has none, the ID
-- the engine will mint for it (S6), here named by its title.
newOrOwnId :: InContext -> Gnid
newOrOwnId c = fromMaybe ("new:" ++ headlineTitle (here c)) (standsFor (meta (here c)))

-- | Where a headline is homed: its own 'nodeRepo', else its nearest
-- occurrence's above it (S7).
homeOf :: InContext -> Maybe Skgrepo
homeOf c = case [ r | h <- here c : ancestors c, Just r <- [nodeRepo (meta h)] ] of
  (r : _) -> Just r
  [] -> Nothing

-- | The ID a child reads back as: the original it stands in place of,
-- if it is a mirror drawn in another's place ('inPlaceOf'), else its
-- own.
readsBackAs :: Headline -> Gnid
readsBackAs h = fromMaybe (fromMaybe ("new:" ++ headlineTitle h) (standsFor (meta h))) (inPlaceOf (meta h))

ownerEditable :: InContext -> Bool
ownerEditable c = case filter ((== Occurrence) . kind . meta) (here c : ancestors c) of
  (o : _) -> editableOccurrence o && DeleteReq `notElem` editRequests (meta o)
  [] -> False

--------------------------------------------------------------------------
-- Layer 2. Inferences.

-- | A named inference: from the baseline and the plan so far, more
-- instructions.
data Inference = Inference
  { inferenceName :: String
  , inference :: Buffer -> Plan -> Q Plan
  }

-- | Run the inferences in order, each seeing what the earlier added.
infer :: Buffer -> Plan -> Q Plan
infer baseline emitted = go inferences emitted
  where
    go [] plan = pure (Plan (drop (length (instructions emitted)) (instructions plan)))
    go (i : rest) plan = do
      more <- inference i baseline plan
      go rest (plan <> more)

-- | The inferences, in the server's order (catalog E, P10 then P21).
-- Order matters: each reads the plan the earlier ones left. A user may
-- add one, or take one out.
inferences :: [Inference]
inferences =
  [ Inference "conflictingVisibility (EI0)" conflictingVisibility
  , Inference "hidesFromRemovedContent (EI1)" hidesFromRemovedContent
  , Inference "placedUnderAMemberAsSuch (EI2)" placedUnderAMemberAsSuch
  , Inference "followeeVisibility (EI3)" followeeVisibility
  , Inference "followerVisibility (EI4)" followerVisibility
  , Inference "deletedFromTheFlockFolder (EI5)" deletedFromTheFlockFolder
  , Inference "hiddenOutsideEdited (EI6)" hiddenOutsideEdited
  , Inference "mirroredContentGestures (EI7, EI8)" mirroredContentGestures
  , Inference "foreignEditsBecomeFollows (EI9, EI12)" foreignEditsBecomeFollows
  ]

-- | EI0. Two parts of the buffer that disagree on whether a note shows
-- another (one hides it, one shows it) refuse the save. A refusal, so
-- it adds nothing here: 'Skg.Domain.Validation.conflictingVisibilityRule'
-- states it.
conflictingVisibility :: Buffer -> Plan -> Q Plan
conflictingVisibility _ _ = pure mempty

-- | EI1. A child removed from an owned note's content, which one of the
-- note's follow partners contains, becomes hidden in the note (so the
-- partner's subtree stops showing it); a hidden note put back in the
-- content is unhidden.
--
-- > removed = [ c | c <- contents H, c not in new ]
-- > hides   = [ c | c <- removed, some partner p contains c ]
-- > unhides = [ h | h <- hides H, h in new ]
hidesFromRemovedContent :: Buffer -> Plan -> Q Plan
hidesFromRemovedContent _ plan = mconcat <$> traverse one (contentLists plan)
  where
    one (h, new) = do
      let n = Node h
      old <- map gnid <$> content n
      hidden <- map gnid <$> hides n
      partners <- (++) <$> follows n <*> followers n
      partnerContent <- map gnid . concat <$> traverse content partners
      let removed = [ c | c <- old, c `notElem` new ]
          newHides = [ c | c <- removed, c `elem` partnerContent ]
          kept = [ x | x <- hidden, x `notElem` new ]
      pure (if null newHides && kept == hidden then mempty
            else Plan [Members h (ListOf Hides) (map (\x -> (x, Nothing)) (nub (kept ++ newHides)))])

-- | EI2. A child the user placed under a followee as such, which it
-- did not contain, joins its content.
placedUnderAMemberAsSuch :: Buffer -> Plan -> Q Plan
placedUnderAMemberAsSuch _ plan = mconcat <$> traverse one [ (m, vs) | Shown m (ListOf Contains) vs <- instructions plan ]
  where
    one (m, visible) = do
      old <- map gnid <$> content (Node m)
      let placed = [ c | c <- visible, c `notElem` old ]
      pure (if null placed then mempty
            else Plan [Members m (ListOf Contains) [ (c, Nothing) | c <- old ++ placed ]])

-- | EI3. The followee-visibility step: what a followee as such showed
-- before and does not now is hidden in the note; a hidden note the
-- user shows under it again is unhidden.
--
-- > drew    = [ c | c <- contents E, c not in (hides R ++ contents R) ]
-- > hides   = [ c | c <- drew, c not in shownUnder E, c not in contentsAfter R ]
-- > unhides = [ h | h <- hides R, h in shownUnder E, h in contents E ]
followeeVisibility :: Buffer -> Plan -> Q Plan
followeeVisibility = visibilityStep Followee

-- | EI4. The follower-visibility step: as EI3, for a follower as such;
-- and a child cut from under it makes the note FOLLOW the follower
-- (they become mutual), so that the hide takes effect where the user
-- made it.
followerVisibility :: Buffer -> Plan -> Q Plan
followerVisibility = visibilityStep Follower

-- | Which side of a follow a member as such is on.
data Side = Followee | Follower
  deriving Eq

visibilityStep :: Side -> Buffer -> Plan -> Q Plan
visibilityStep side baseline plan =
  mconcat <$> traverse one (memberSignals baseline plan)
  where
    one (r, e, shownNowUnder) = do
      followees <- map gnid <$> follows (Node r)
      let sideOfE = if e `elem` followees then Followee else Follower
      if sideOfE /= side then pure mempty else step r e shownNowUnder
    step r e shownNowUnder = do
      contentE <- map gnid <$> content (Node e)
      hidesR <- map gnid <$> hides (Node r)
      contentR <- map gnid <$> content (Node r)
      let drew = [ c | c <- contentE, c `notElem` hidesR, c `notElem` contentR ]
          newHides = [ c | c <- drew, c `notElem` shownNowUnder ]
          unhides = [ h | h <- hidesR, h `elem` shownNowUnder, h `elem` contentE ]
          hides' = nub ((hidesR \\ unhides) ++ newHides)
          follow = [ Members r (ListOf Follows) [(e, Nothing)] | side == Follower, not (null newHides) ]
      pure (if hides' == hidesR then Plan follow
            else Plan (Members r (ListOf Hides) (map (\x -> (x, Nothing)) hides') : follow))

-- | The members as such the baseline drew, with what the saved buffer
-- shows under each: (the note, the member, what is shown under it).
-- E13's signal.
memberSignals :: Buffer -> Plan -> [(Gnid, Gnid, [Gnid])]
memberSignals baseline plan =
  [ (r, e, vs) | (r, es) <- drawnFlockMembers baseline, e <- es
               , Shown e' (ListOf Contains) vs <- instructions plan, e' == e ]

-- | EI5. A member the user deleted from the flock folder, which it no
-- longer follows, is hidden.
deletedFromTheFlockFolder :: Buffer -> Plan -> Q Plan
deletedFromTheFlockFolder baseline plan =
  pure (mconcat [ hideAll n gone | (n, shownBefore) <- drawnFlockMembers baseline
                                 , let shownAfter = concat [ vs | Shown n' (ListOf Follows) vs <- instructions plan, n' == n ]
                                 , let gone = shownBefore \\ shownAfter
                                 , not (null gone) ])
  where hideAll n gs = Plan [Members n (ListOf Hides) [ (g, Nothing) | g <- gs ]]

-- | The flock folders the baseline drew: each note, with its members.
drawnFlockMembers :: Buffer -> [(Gnid, [Gnid])]
drawnFlockMembers baseline =
  [ (owner, mapMaybe (standsFor . meta) (children c))
  | c <- everyHeadline baseline
  , kind (meta (here c)) == Folder (FolderKind "flockFolder")
  , Just owner <- [ownerGnid c] ]

-- | EI6. The hidden-outside folder, edited: a member added is hidden,
-- a member removed (that no partner contains) is unhidden.
hiddenOutsideEdited :: Buffer -> Plan -> Q Plan
hiddenOutsideEdited _ plan = mconcat <$> traverse one [ (h, vs) | Shown h (ListOf Hides) vs <- instructions plan ]
  where
    one (h, shown) = do
      current <- map gnid <$> hides (Node h)
      partners <- (++) <$> follows (Node h) <*> followers (Node h)
      inside <- map gnid . concat <$> traverse content partners
      let replaceable = [ g | g <- current, g `notElem` inside ]
          unhides = [ g | g <- replaceable, g `notElem` shown ]
          added = [ g | g <- shown, g `notElem` current ]
          after = (current \\ unhides) ++ added
      pure (if after == current then mempty
            else Plan [Members h (ListOf Hides) [ (g, Nothing) | g <- after ]])

-- | EI7, EI8. The mirrored-content folder reads back by gestures
-- against the baseline: a member the user deleted is hidden (EI7);
-- a member moved under its note becomes its content (EI8, "plan 1").
mirroredContentGestures :: Buffer -> Plan -> Q Plan
mirroredContentGestures baseline plan =
  pure (mconcat [ Plan [Members n (ListOf Hides) [ (g, Nothing) | g <- gone ]]
                | (n, before) <- drawnMirroredContent baseline
                , let now = concat [ vs | Shown n' MirroredContentShown vs <- instructions plan, n' == n ]
                , let gone = before \\ now
                , not (null gone) ])

drawnMirroredContent :: Buffer -> [(Gnid, [Gnid])]
drawnMirroredContent baseline =
  [ (owner, mapMaybe (standsFor . meta) (children c))
  | c <- everyHeadline baseline
  , kind (meta (here c)) == Folder (FolderKind "mirroredContentFolder")
  , Just owner <- [ownerGnid c] ]

-- | EI9, EI12. An edit of a note the user does not own becomes a
-- follower of it, homed where the user may write, carrying the edit;
-- a new headline under that note is homed with the follower.
-- (Which skgrepo the follower gets, S8, is the engine's.)
foreignEditsBecomeFollows :: Buffer -> Plan -> Q Plan
foreignEditsBecomeFollows _ plan = mconcat <$> traverse one (nub [ g | Text g _ _ <- instructions plan ])
  where
    one g = do
      known <- resolve g
      case known of
        Nothing -> pure mempty
        Just n -> do
          mine <- isMine n
          if mine then pure mempty else do
            r <- followerHome n
            pure (Plan [FollowInto g r])

-- | PROMISE (S8): the skgrepo a follower of a foreign note gets: the
-- most public owned skgrepo the restriction shows that is no more
-- public than where the user keeps the note's containers.
followerHome :: Node -> Q Skgrepo
followerHome _ = pure (Skgrepo "the engine's choice")

--------------------------------------------------------------------------
-- Layer 3. Completion.

-- | S1, S2, S4, EF2: what the plan leaves as it was.
complete :: Plan -> Q Plan
complete plan = unchangedDropped plan

-- | S2, the weave: the members the restriction HID keep their places
-- among the members the buffer SHOWS. Each hidden member stays right
-- after the shown member it followed in the graph's list (or at the
-- front, if none preceded it).
--
-- > positioned d = d in buffer
-- > anchor d     = last [ p | p <- graph, p before d, positioned p ]   -- none = START
-- > run a        = [ d | d <- graph, not (positioned d), not (visible d), anchor d == a ]
-- > weave        = run START ++ concat [ b : run b | b <- distinct buffer ]
weave :: Eq a => (a -> Bool) -> [a] -> [a] -> [a]
weave visible graphList bufferList =
  run Nothing ++ concat [ b : run (Just b) | b <- nub bufferList ]
  where
    positioned d = d `elem` bufferList
    anchor d = case [ p | p <- takeWhile (/= d) graphList, positioned p ] of
      [] -> Nothing
      ps -> Just (last ps)
    run a = [ d | d <- graphList, not (positioned d), not (visible d), anchor d == a ]

-- | S4: the skgrepo a membership is kept in: the one the user asked
-- for, else the one it already had, else the recorder's home made no
-- more public than the member's; never more public than the
-- recorder's home.
relRepoOf :: Node -> Gnid -> Maybe Skgrepo -> Q Skgrepo
relRepoOf recorderN memberG asked = do
  recHome <- home recorderN
  existing <- memberships recorderN
  let sticky = [ relRepo ms | ms <- existing, member ms == memberG ]
  memberHome <- resolve memberG >>= traverse home
  defaultRepo <- case memberHome of
    Nothing -> pure recHome
    Just mh -> do
      morePublic <- morePublicThan mh recHome
      pure (if morePublic then recHome else mh)
  let chosen = fromMaybe (case sticky of
                             (r : _) -> r
                             [] -> defaultRepo) asked
  tooPublic <- morePublicThan chosen recHome
  pure (if tooPublic then recHome else chosen)

-- | EF2: an instruction that would change nothing is dropped. (A
-- 'Text' equal to the graph's text, a 'Members' list equal to the
-- graph's list.)
unchangedDropped :: Plan -> Q Plan
unchangedDropped (Plan is) = Plan . concat <$> traverse keep is
  where
    keep i@(Text g t b) = do
      known <- resolve g
      case known of
        Nothing -> pure [i]
        Just n -> do
          t0 <- title n
          b0 <- body n
          pure [ i | t /= Just t0 || b /= Just b0 ]
    keep i@(Members g (ListOf r) ms) = do
      now <- map gnid <$> related r Out (Node g)
      pure [ i | map fst ms /= now ]
    keep i = pure [i]

--------------------------------------------------------------------------
-- Warnings.

-- | W1: a headline that the save reads as no member of anything,
-- under a note whose content is drawn only in part: it will not be
-- found where the user put it.
orphans :: Buffer -> [InContext]
orphans b = [ c | c <- everyHeadline b
                , kind (meta (here c)) == Occurrence
                , (p : _) <- [ancestors c]
                , contentInPart (meta p) ]


--------------------------------------------------------------------------
-- Helpers.

ownerGnid :: InContext -> Maybe Gnid
ownerGnid c = case kind (meta (here c)) of
  Occurrence -> standsFor (meta (here c))
  _ -> case filter ((== Occurrence) . kind . meta) (ancestors c) of
    (o : _) -> standsFor (meta o)
    [] -> Nothing

contentLists :: Plan -> [(Gnid, [Gnid])]
contentLists plan = [ (h, map fst ms) | Members h (ListOf Contains) ms <- instructions plan ]
