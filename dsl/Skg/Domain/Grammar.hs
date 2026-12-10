-- | PROPOSAL, not wired to the server.
--
-- THE BUFFER'S GEOMETRIC GRAMMAR.
--
-- Jeff's note: the grammar "subsumes buffer validation, save
-- generation and view construction". This module is that claim made
-- concrete. A buffer is made of POSITIONS: the content under a note,
-- each kind of folder, the members of a folder. Each position is
-- declared ONCE, as a 'Position' record, and the declaration says
--
-- * what belongs there ('goal'), which VIEW CONSTRUCTION draws
--   ('Skg.Domain.View');
-- * how what the user leaves there reads back ('readBack'), which
--   SAVE GENERATION reads ('Skg.Domain.Save');
-- * what may stand there and under what ('under', 'accepts', 'once',
--   'distinct'), which BUFFER VALIDATION checks
--   ('Skg.Domain.Validation': about sixty of its rules are not written
--   anywhere; they are derived from these fields).
--
-- Today the server says each of these three things in a different
-- place: the refresh's goal functions, the save's traversal, and
-- 'local.rs'. They agree because people made them agree. Here they
-- cannot disagree, since there is one declaration; and a USER can
-- define a new kind of folder ('followersContainersFolder', at the
-- end, is an example) and have it drawn, read back and validated with
-- no other code.
--
-- HOW TO READ A POSITION. Most are a few lines:
--
-- > hiderFolder = (folderPosition "hiderFolder" (pathGoal hidersP))
-- >   { appears = OnRequest "hides", whenEmpty = Goes, draws = chainHolders }
--
-- reads: "the hider folder stands under an occurrence (the default);
-- its members are the notes that hide the occurrence's note; it is
-- drawn when the user asks for the 'hides' folders; it goes away when
-- empty; its members are drawn write-protected, each with its
-- containerward chain". Everything not said takes the default of
-- 'folderPosition' (read-only, unordered, unique among siblings, ...).
--
-- WHAT IS NOT HERE (the engine's, not the user's; see the README):
-- the walk's budget of editable occurrences; which occurrence "holds"
-- a note's editability when it is shown twice; how a viewnode changes
-- kind in place; how two subtrees that show one note merge; and the
-- diff view's merging of two versions of a list ('straddle'). Each is
-- a builtin with a one-sentence promise, as Claude proposed on
-- 2026-12-04 ("builtins with a stated promise").
--
-- Names follow the server's today ("follow", "flock folder"); the
-- catalogs these rules were collected in say "fork".
module Skg.Domain.Grammar
  ( -- * The grammar
    grammar
  , descriptorOrder
  , positionFor
    -- * The positions (catalog C's C1-C31)
  , bufferRoot
  , contentOfEditable
  , contentOfWriteProtected
  , contentOfFolloweeAsSuch
  , contentOfFollowerAsSuch
  , containerwardChainContent
  , ghostOldContent
  , ghostElsewhere
  , unknownViewnode
  , restrictedViewnode
  , tombstone
  , flockFolder
  , hiderFolder
  , hiddenFolder
  , containerFolder
  , mentionerFolder
  , integratedElsewhereFolder
  , hiddenInFollowPartnerFolder
  , hiddenByFollowerFolder
  , hiddenOutsideOfFollowPartnersFolder
  , mirroredContentFolder
  , hiddenMirroredContentFolder
  , integratedMirroredContentFolder
  , aliasFolder
  , idFolder
  , flagsFolder
  , illegalEditFolder
  , acquiredFolder
  , acquiredByFolder
  , propertyMemberAsParent
  , changeViewnodeAsParent
    -- * A user's own folder
  , followersContainersFolder
    -- * Positions, and their parts
  , Position (..)
  , Parties (..)
  , Mode (..)
  , Item (..)
  , Under (..)
  , matches
  , ReadBack (..)
  , Draws (..)
  , Appears (..)
  , WhenEmpty (..)
  , Extent (..)
  , Stray (..)
  , Accepts
    -- * Building positions
  , contentPosition
  , folderPosition
  , pathGoal
  , noGoal
  , item
    -- * Words the positions share
  , memberAsSuch
  , editableOccurrence
  , readsClaims
  , claims
  , keepersElsewhere
  , flockMembers
  , whatAMemberShows
  ) where

import Prelude hiding (id, (.))
import Control.Category ((.))
import Data.List (nub, (\\))
import Skg.Core.Buffer
import Skg.Core.Graph
import Skg.Core.Instruction (Role (..))
import Skg.Core.Path
import Skg.Core.Query (filterM)

-- | C32: the order the folders under an occurrence stand in, when the
-- server draws them. (A folder the user moved keeps its place; this
-- is where a newly drawn one goes.) The illegal-edit folder first, so
-- that a refusal's cause is the first thing under the note.
descriptorOrder :: [String]
descriptorOrder =
  [ "illegalEditFolder", "aliasFolder", "idFolder", "flagsFolder"
  , "integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"
  , "flockFolder", "mirroredContentFolder", "containerFolder", "mentionerFolder"
  , "hiderFolder", "hiddenFolder", "acquiredFolder", "acquiredByFolder" ]

-- | The position a headline's children stand in: for a folder, the
-- folder's own position; for anything else, the position of its
-- content. Nothing: no position accepts it there, and validation
-- refuses ('Skg.Domain.Validation', "unsayable").
positionFor :: InContext -> Maybe Position
positionFor c = case filter (\p -> matches (under p) c) grammar of
  (p : _) -> Just p
  [] -> Nothing

-- | Every position the server draws, in the order 'positionFor' tries
-- them: the first whose 'under' matches is the one. The order matters
-- only where two patterns overlap, and each overlap is commented at the
-- position that wins it.
grammar :: [Position]
grammar =
  [ bufferRoot
    -- An occurrence's own content: as such (under a flock folder) before
    -- the chain, the chain before the ordinary two.
  , contentOfFolloweeAsSuch, contentOfFollowerAsSuch
  , containerwardChainContent
  , contentOfEditable, contentOfWriteProtected
  , ghostOldContent, ghostElsewhere
  , unknownViewnode, restrictedViewnode, tombstone
  , propertyMemberAsParent, changeViewnodeAsParent
    -- Folders: under a member as such, under a flock folder, then under
    -- any occurrence.
  , integratedElsewhereFolder, hiddenInFollowPartnerFolder, hiddenByFollowerFolder
  , hiddenOutsideOfFollowPartnersFolder
  , hiddenMirroredContentFolder, integratedMirroredContentFolder
  , flockFolder, hiderFolder, hiddenFolder, containerFolder, mentionerFolder
  , mirroredContentFolder, aliasFolder, idFolder, flagsFolder, illegalEditFolder
  , acquiredFolder, acquiredByFolder
  ]

--------------------------------------------------------------------------
-- The positions. Each comment names the catalog entry it translates.

-- | C1. The buffer root. It has no goal: what stands under it is what
-- the user asked to see. Every occurrence under it claims, and is
-- warranted by the graph (that is what "a root" means).
bufferRoot :: Position
bufferRoot = (contentPosition "bufferRoot" noGoal)
  { under = AtTheRoot
  , extent = NoExtent
  , accepts = \k -> k `elem` [Occurrence, Ghost, Unknown, Restricted, Tombstone]
  }

-- | C3. The content of a write-protected occurrence (a search hit, a
-- member of a folder): the same goal, but nothing is drawn that is not
-- already there, and nothing is read back.
contentOfWriteProtected :: Position
contentOfWriteProtected = contentOfEditable
  { name = "contentOfWriteProtected"
  , under = Under [isKind Occurrence] (\c -> not (editableOccurrence (here c)) && not (memberAsSuch c))
  , readBack = ReadsNothing
  , extent = NoExtent
  , stray = Stays
  }

-- | C2. The content of an editable occurrence: what its note
-- contains, in the note's order, each member once. The members claim,
-- so a member the user removes stops being content, and one the user
-- adds becomes content. Each is drawn write-protected, asking to be
-- made editable unless another occurrence already holds its note's
-- editability (the engine's "held" state).
contentOfEditable :: Position
contentOfEditable = (contentPosition "contentOfEditable" (pathGoal contentP))
  { under = Under [isKind Occurrence] (\c -> editableOccurrence (here c) && not (memberAsSuch c))
  , ordered = True
  , readBack = ReadsAs (ListOf Contains)
  , draws = WriteProtectedAskingToBeEditable
  , stray = ClaimingVanishes
  }

-- | C5. A follower "as such": the same goal, claiming nothing. Cutting
-- a child from under it hides that child in the note, and makes the
-- note follow the follower (the engine's "forker-visibility step",
-- 'Skg.Domain.Save.followerVisibility').
contentOfFollowerAsSuch :: Position
contentOfFollowerAsSuch = contentOfFolloweeAsSuch
  { name = "contentOfFollowerAsSuch"
  , under = Under [isKind Occurrence, isFolderKind "flockFolder", isKind Occurrence]
                  (not . claims . here)
  }

-- | C4. A followee "as such": an occurrence standing in a flock folder
-- as one of the note's followees, claiming. What it shows is what it
-- contains that the note neither hides nor contains itself, and that
-- no other note the user owns keeps ('whatAMemberShows'). Writing
-- under it is writing in the followee; this is how a user takes up
-- part of what they follow.
contentOfFolloweeAsSuch :: Position
contentOfFolloweeAsSuch = (contentPosition "contentOfFolloweeAsSuch" whatAMemberShows)
  { under = Under [isKind Occurrence, isFolderKind "flockFolder", isKind Occurrence]
                  (\c -> claims (here c) && warrantOf (here c) == ByGraph)
  , ordered = True
  , readBack = ReadsAsSuch
  , stray = ClaimingVanishes
  }

-- | C6. The containerward chain: under a write-protected member of a
-- folder whose members carry the chain, the notes that contain it, and
-- under those, theirs. Drawn once, with the member.
containerwardChainContent :: Position
containerwardChainContent = (contentPosition "containerwardChain" (pathGoal containersP))
  { under = Under [isKind Occurrence] holdsChain
  , draws = WriteProtectedClaimingNothing
  , extent = NoExtent
  , stray = Stays
  }

-- | C7. A ghost's old content, in the diff view: what its note
-- contained at HEAD (the engine's 'straddle' supplies both versions).
-- Drawn in full unless the same ghost stands above it (a cycle).
ghostOldContent :: Position
ghostOldContent = (contentPosition "ghostOldContent" (pathGoal contentP))
  { under = Under [isKind Ghost] inContentPosition
  , modes = [DiffView]
  , ordered = True
  }

-- | C8. A ghost anywhere else: nothing under it is anything.
ghostElsewhere :: Position
ghostElsewhere = (contentPosition "ghostElsewhere" noGoal)
  { under = Under [isKind Ghost] (const True), extent = NoExtent, stray = Stays }

-- | C9, C10. An ID no note answers to, and a note the restriction
-- keeps out: "what stands under it is no member of it". Its own claim
-- is read (it keeps its place in its parent's list).
unknownViewnode, restrictedViewnode :: Position
unknownViewnode = (contentPosition "unknown" noGoal)
  { under = Under [isKind Unknown] (const True), extent = NoExtent, stray = Stays }
restrictedViewnode = unknownViewnode
  { name = "restricted", under = Under [isKind Restricted] (const True) }

-- | C11. A tombstone: where something could no longer be said. It
-- goes when emptied; an occurrence under it that nothing contains is
-- unwarranted.
tombstone :: Position
tombstone = (contentPosition "tombstone" noGoal)
  { under = Under [isKind Tombstone] (const True)
  , extent = NoExtent, whenEmpty = Goes, stray = Stays }

-- | C12. The flock folder: the note's followees (claimable, read back
-- as what it follows), then the notes that follow it but that it does
-- not follow, then the indirect ones (mirrors of mirrors), by
-- distance. Drawn unasked under an editable occurrence that asks to
-- be edited and has a follow partner.
flockFolder :: Position
flockFolder = (folderPosition "flockFolder" (\p -> flockMembers (noteN p)))
  { ordered = True
  , readBack = ReadsAs (ListOf Follows)
  , draws = WriteProtectedAskingToBeEditable
  , appears = Unasked "follows" hasFollowPartner
  , whenEmpty = KeptWhenEmpty
  , stray = VanishesWhenHidden
  , accepts = \k -> isMemberKind k || k == Ghost
                    || k `elem` map (Folder . FolderKind)
                         [ "hiddenOutsideOfFollowPartnersFolder"
                         , "hiddenMirroredContentFolder", "integratedMirroredContentFolder" ]
  , distinct = False  -- duplicates are dropped by the read-back, not refused
  }

-- | C13. The hider folder: the notes that hide this one.
hiderFolder :: Position
hiderFolder = (folderPosition "hiderFolder" (pathGoal hidersP))
  { appears = OnRequest "hides", whenEmpty = Goes, draws = ChainHolders }

-- | C14. The hidden folder: what this note hides. A member that the
-- note no longer hides (in the whole graph) vanishes.
hiddenFolder :: Position
hiddenFolder = (folderPosition "hiddenFolder" (pathGoal hidesP))
  { appears = OnRequest "hides", whenEmpty = Goes, draws = ChainHolders
  , stray = VanishesWhenHidden }

-- | C15. The containers folder: the notes that contain this one, less
-- those the view already shows above it. Drawn unasked under a newly
-- drawn member of a flock folder or of an integrated-elsewhere folder.
containerFolder :: Position
containerFolder =
  (folderPosition "containerFolder"
     (\p -> filter ((`notElem` viewAncestors p) . gnid . itemNode)
              <$> pathGoal containersP p))
  { appears = OnRequest "containers", whenEmpty = Goes, draws = ChainHolders }

-- | C16. The mentioners folder: the notes that link to this one.
mentionerFolder :: Position
mentionerFolder = (folderPosition "mentionerFolder" (pathGoal mentionersP))
  { appears = OnRequest "mentioners", whenEmpty = Goes, draws = ChainHolders }

-- | C17. Under a followee as such: what it contains that the user
-- keeps elsewhere (so the followee's content does not show it). Drawn
-- unasked when there is any.
integratedElsewhereFolder :: Position
integratedElsewhereFolder =
  (folderPosition "integratedElsewhereFolder" $ \p -> case memberM p of
     Nothing -> pure []
     Just m -> do
       kids <- content m
       hidden <- hides (noteN p)
       kept <- filterM (\c -> not . null <$> keepersElsewhere c m) (kids \\ hidden)
       pure (map item kept))
  { under = underAMemberAsSuch "integratedElsewhereFolder"
  , appears = UnaskedWhenNonEmpty
  , whenEmpty = Goes
  , draws = WriteProtectedClaimingNothing
  , stray = Vanishes
  }

-- | C18. Under a member as such: what the note hides that the member
-- contains.
hiddenInFollowPartnerFolder :: Position
hiddenInFollowPartnerFolder =
  (folderPosition "hiddenInFollowPartnerFolder" $ \p -> case memberM p of
     Nothing -> pure []
     Just m -> do
       hidden <- hides (noteN p)
       kids <- content m
       pure [item h | h <- hidden, h `elem` kids])
  { under = underAMemberAsSuch "hiddenInFollowPartnerFolder"
  , appears = UnaskedWhenNonEmpty, whenEmpty = Goes }

-- | C19. Under a follower as such: what the follower hides of the
-- note's content. (The parties of C18, swapped.)
hiddenByFollowerFolder :: Position
hiddenByFollowerFolder =
  (folderPosition "hiddenByFollowerFolder" $ \p -> case memberM p of
     Nothing -> pure []
     Just m -> do
       hidden <- hides m
       kids <- content (noteN p)
       pure [item h | h <- hidden, h `elem` kids])
  { under = underAMemberAsSuch "hiddenByFollowerFolder"
  , appears = UnaskedWhenNonEmpty, whenEmpty = Goes
  , stray = VanishesUnlessFollowerAsSuch }

-- | C20. Under the flock folder: what the note hides that none of its
-- follow partners contains (so no member's subtree shows it). The
-- user may edit it: a member added is a hide, a member removed an
-- unhide.
hiddenOutsideOfFollowPartnersFolder :: Position
hiddenOutsideOfFollowPartnersFolder =
  (folderPosition "hiddenOutsideOfFollowPartnersFolder" $ \p -> do
     hidden <- hides (noteN p)
     partners <- flockMembers (noteN p)
     inside <- concat <$> traverse (content . itemNode) partners
     pure [item h | h <- hidden, h `notElem` inside])
  { under = Under [ isFolderKind "hiddenOutsideOfFollowPartnersFolder"
                  , isFolderKind "flockFolder", isKind Occurrence ] (const True)
  , readBack = ReadsAsSubset (ListOf Hides)
  , appears = UnaskedWhenNonEmpty
  , whenEmpty = Goes
  , draws = ChainHolders
  , stray = ClaimingVanishes
  }

-- | C22. Under the mirrored-content folder: what the note hides that
-- a non-editable partner contains and no editable partner does.
hiddenMirroredContentFolder :: Position
hiddenMirroredContentFolder =
  (folderPosition "hiddenMirroredContentFolder" $ \p -> do
     hidden <- hides (noteN p)
     partners <- map itemNode <$> flockMembers (noteN p)
     let (editable, notEditable) = splitEditable p partners
     inNot <- concat <$> traverse content notEditable
     inEd <- concat <$> traverse content editable
     pure (map item (reverse [h | h <- hidden, h `elem` inNot, h `notElem` inEd])))
  { under = Under [ isFolderKind "hiddenMirroredContentFolder"
                  , isFolderKind "mirroredContentFolder", isKind Occurrence ] (const True)
  , modes = [ContentView], ordered = True, readBack = ReadsGestures
  , appears = UnaskedWhenNonEmpty, whenEmpty = Goes, stray = Vanishes }

-- | C23. Under the mirrored-content folder: what the non-editable
-- partners keep elsewhere, less what the note contains, what the
-- mirrored-content folder itself shows, and what the editable partners
-- show or keep elsewhere.
integratedMirroredContentFolder :: Position
integratedMirroredContentFolder =
  (folderPosition "integratedMirroredContentFolder" $ \p -> do
     partners <- map itemNode <$> flockMembers (noteN p)
     let (editable, notEditable) = splitEditable p partners
         elsewhere m = do
           kids <- content m
           filterM (\c -> not . null <$> keepersElsewhere c m) kids
     candidates <- concat <$> traverse elsewhere notEditable
     mine <- content (noteN p)
     alreadyShown <- map itemNode <$> goal mirroredContentFolder p
     byEditable <- concat <$> traverse (\m -> (++) <$> (map itemNode <$> showsOf m (noteN p))
                                                     <*> elsewhere m) editable
     pure (map item (reverse (nub [ c | c <- candidates, c `notElem` mine
                                      , c `notElem` alreadyShown, c `notElem` byEditable ]))))
  { under = Under [ isFolderKind "integratedMirroredContentFolder"
                  , isFolderKind "mirroredContentFolder", isKind Occurrence ] (const True)
  , modes = [ContentView], ordered = True
  , appears = UnaskedWhenNonEmpty, whenEmpty = Goes, stray = Vanishes
  , draws = WriteProtectedClaimingNothing }

-- | C21. The mirrored-content folder: what the note's follow partners
-- show that no editable partner already shows, in reverse priority.
-- It claims, but nothing is read back from it as a list: two gestures
-- against the baseline are ('Skg.Domain.Save.mirroredContentGestures').
-- Content view only.
mirroredContentFolder :: Position
mirroredContentFolder =
  (folderPosition "mirroredContentFolder" $ \p -> do
     partners <- map itemNode <$> flockMembers (noteN p)
     let notEditable = [m | m <- partners, gnid m `notElem` editableFlockMembers p]
         editable = [m | m <- partners, gnid m `elem` editableFlockMembers p]
     shownByEditable <- concat <$> traverse (\m -> map itemNode <$> showsOf m (noteN p)) editable
     shown <- concat <$> traverse (\m -> map itemNode <$> showsOf m (noteN p)) notEditable
     pure (map item (reverse (nub (filter (`notElem` shownByEditable) shown)))))
  { modes = [ContentView]
  , ordered = True
  , readBack = ReadsGestures
  , appears = OnRequest "mirroredContent"
  , whenEmpty = KeptWhenEmpty
  , stray = Vanishes
  , accepts = \k -> isMemberKind k
                    || k `elem` map (Folder . FolderKind)
                         ["hiddenMirroredContentFolder", "integratedMirroredContentFolder"]
  }

-- | C24. The alias folder: the note's aliases, read back as its alias
-- list. Its members are 'AliasMember's, not notes.
aliasFolder :: Position
aliasFolder = (folderPosition "aliasFolder" noGoal)
  { readBack = ReadsAs AliasList
  , appears = OnRequest "aliases"
  , whenEmpty = KeptWhenEmpty
  , stray = ClaimingVanishes
  , accepts = (`elem` [AliasMember, Tombstone])
  , acceptsClaimingOnly = True
  }

-- | C25. The ID folder: the note's IDs, its primary ID first. Not
-- editable: an edit of it is refused (IDFolder_Edited).
idFolder :: Position
idFolder = (folderPosition "idFolder" noGoal)
  { appears = Never, whenEmpty = Goes, accepts = (`elem` [IdMember, Tombstone])
  , refusesEdits = True }

-- | C26. The flags folder: the note's flags, in the server's order.
-- Kept when empty: an empty one says the note has no flag set. Flags
-- are set by edit requests, not by editing this folder.
flagsFolder :: Position
flagsFolder = (folderPosition "flagsFolder" noGoal)
  { appears = OnRequest "flags", whenEmpty = KeptWhenEmpty
  , accepts = (`elem` [FlagMember, Tombstone, Occurrence]) }

-- | C27. The illegal-edit folder: what a refused edit of a foreign
-- note would have put there, so the user can move it somewhere they
-- may write. Drawn unasked while any such edit exists; removed when
-- none does. Content view only.
illegalEditFolder :: Position
illegalEditFolder = (folderPosition "illegalEditFolder" noGoal)
  { modes = [ContentView], appears = UnaskedWhenNonEmpty, whenEmpty = KeptWhenEmpty
  , stray = Stays }

-- | C29. In the diff view, under a ghost: the note that acquired it.
acquiredByFolder :: Position
acquiredByFolder = acquiredFolder
  { name = "acquiredByFolder"
  , under = Under [isFolderKind "acquiredByFolder", isKind Ghost] (const True) }

-- | C28. In the diff view, the notes this one acquired by a merge
-- since HEAD, each drawn as a ghost.
acquiredFolder :: Position
acquiredFolder = (folderPosition "acquiredFolder" noGoal)
  { modes = [DiffView], appears = UnaskedWhenNonEmpty, whenEmpty = Goes }

-- | C30. A property member (an alias, an ID, a flag) as a parent:
-- nothing under it is anything.
propertyMemberAsParent :: Position
propertyMemberAsParent = (contentPosition "propertyMember" noGoal)
  { under = Under [(`elem` [AliasMember, IdMember, FlagMember])] (const True)
  , extent = NoExtent, stray = Stays
  , accepts = (== Occurrence), acceptsClaimingOnly = True }

-- | C31. A change viewnode as a parent (diff view): an old text holds
-- its body's diff; the others hold nothing.
changeViewnodeAsParent :: Position
changeViewnodeAsParent = (contentPosition "changeViewnode" noGoal)
  { under = Under [isChange] (const True)
  , modes = [DiffView], extent = NoExtent
  , accepts = (== Change BodyDiff) }

--------------------------------------------------------------------------
-- A user's own folder.

-- | AN EXAMPLE OF WHAT A USER COULD ADD: a folder of the notes that
-- contain this note's followers, drawn on the request
-- '(folder followersContainers)'. One declaration, and it is drawn,
-- validated (its members must be notes; it is unique among its
-- siblings) and, being read-only, never read back. The path says what
-- it shows, in words a user can check against the definition:
-- @describe (containersP . followersP)@ is "containers of followers".
followersContainersFolder :: Position
followersContainersFolder =
  (folderPosition "followersContainersFolder" (pathGoal (containersP . followersP)))
  { appears = OnRequest "followersContainers", whenEmpty = Goes }

--------------------------------------------------------------------------
-- What a position is.

-- | One position of the grammar.
data Position = Position
  { name :: String
    -- ^ For a folder, its atom ('FolderKind'); for a content slot, a
    -- name for messages.
  , isFolderPosition :: Bool
    -- ^ A folder stands as a headline of its own; a content slot is
    -- the children of the headline that holds it.
  , under :: Under
    -- ^ Where it stands: the kinds of the headline that holds it and
    -- of that one's ancestors, nearest first, and any further test.
  , modes :: [Mode]
    -- ^ The views it may stand in.
  , goal :: Parties -> Q [Item]
    -- ^ VIEW: what belongs there.
  , ordered :: Bool
    -- ^ Whether the goal's order is the order drawn (and read back);
    -- unordered goals keep the buffer's order.
  , readBack :: ReadBack
    -- ^ SAVE: what its claiming children read back as.
  , draws :: Draws
    -- ^ VIEW: how each member is drawn.
  , appears :: Appears
    -- ^ VIEW, folders only: when the folder is drawn.
  , whenEmpty :: WhenEmpty
  , extent :: Extent
  , stray :: Stray
    -- ^ VIEW: what becomes of a child the goal no longer names.
  , accepts :: Accepts
    -- ^ VALIDATION: the kinds that may stand there (A44, A53, ...).
  , acceptsClaimingOnly :: Bool
    -- ^ Whether 'accepts' judges only claiming children (catalog A's
    -- "ONLY*") or all of them ("ONLY").
  , once :: Bool
    -- ^ VALIDATION: unique among its siblings (A46, A54, ...).
  , distinct :: Bool
    -- ^ VALIDATION: its claiming members name distinct notes (A55, A59,
    -- A63, ...).
  , refusesEdits :: Bool
    -- ^ VALIDATION: any edit of it is refused (the ID folder).
  }

-- | Who a position is about. For most positions only the note N (the
-- nearest occurrence at or above it) matters; under a member as such,
-- also the member M; a few goals read the view itself.
data Parties = Parties
  { noteN :: Node
  , memberM :: Maybe Node
  , mode :: Mode
  , viewAncestors :: [Gnid]
    -- ^ The notes the view shows above it (the containers folder
    -- leaves them out).
  , editableFlockMembers :: [Gnid]
    -- ^ The members of N's flock folder that the buffer shows
    -- editable (the mirrored-content folders read this: catalog C's
    -- "E", a reading of a sibling subtree).
  }

-- | The content view, or the diff view.
data Mode = ContentView | DiffView
  deriving (Eq, Show)

-- | One thing a goal names.
data Item = Item
  { itemNode :: Node
  , itemRelRepo :: Maybe Skgrepo
    -- ^ The skgrepo of its record, when it differs from N's home.
  , claimable' :: Bool
    -- ^ Whether it claims (for a flock folder: the followees do; the
    -- other partners do not).
  } deriving (Eq, Show)

-- | Where a position stands.
data Under
  = AtTheRoot
  | Under [Kind -> Bool] (InContext -> Bool)
    -- ^ The kinds of the holder, its parent, ..., nearest first; then a
    -- test of the holder in its context.

matches :: Under -> InContext -> Bool
-- The buffer root is not a headline, so no headline's children stand
-- in it: validation judges the root's children by 'bufferRoot' itself.
matches AtTheRoot _ = False
matches (Under kindTests test) c =
  and (zipWith ($) kindTests (map (kind . meta) (here c : ancestors c)))
  && length (here c : ancestors c) >= length kindTests
  && test c

-- | How a position's claiming children read back.
data ReadBack
  = ReadsNothing
  | ReadsAs Role
    -- ^ As the note's whole list for ROLE, in order.
  | ReadsAsSubset Role
    -- ^ As the part of the note's ROLE list it shows: what is missing
    -- is removed, what is added is added, the rest is kept.
  | ReadsAsSuch
    -- ^ As the member's own content (writing in a followee as such).
  | ReadsGestures
    -- ^ Not as a list: by comparing it with the baseline
    -- ('Skg.Domain.Save.mirroredContentGestures').
  deriving (Eq, Show)

-- | How a position draws its members.
data Draws
  = WriteProtectedAskingToBeEditable
    -- ^ Write-protected, carrying 'editableView' unless the note's
    -- editability is held elsewhere (then a plain repeat).
  | WriteProtectedClaimingNothing
  | ChainHolders
    -- ^ Write-protected, each with its containerward chain (C6).
  deriving (Eq, Show)

-- | When a folder is drawn.
data Appears
  = OnRequest String
    -- ^ When the user asks: '(viewRequests (folder NAME))'.
  | Unasked String (Parties -> Q Bool)
    -- ^ Without asking, when the test holds; also on that request.
  | UnaskedWhenNonEmpty
  | Never
    -- ^ Only if the buffer already holds it.

data WhenEmpty = KeptWhenEmpty | Goes
  deriving (Eq, Show)

-- | How much of the goal is drawn: all of it, or only what the buffer
-- already shows (reordered to the goal's order).
data Extent = All | NoExtent
  deriving (Eq, Show)

-- | What becomes of a child the goal does not name (an "unwarranted"
-- child).
data Stray
  = Vanishes
  | Stays
    -- ^ Stays, marked unwarranted.
  | ClaimingVanishes
    -- ^ A claiming child vanishes; one claiming nothing stays, marked
    -- unwarranted.
  | VanishesWhenHidden
    -- ^ Vanishes when the note hides it.
  | VanishesUnlessFollowerAsSuch
  deriving (Eq, Show)

type Accepts = Kind -> Bool

-- | A folder, with the defaults: under an occurrence, unique among its
-- siblings, members are notes, read-only, drawn on request.
--
-- Not inside a flock folder: a member of one is drawn "to a depth of
-- one" (its content, and nothing under that), so no folder stands
-- below it unless its position says so (C17-C19 do). Without this
-- bound, two notes that follow each other would draw each other's
-- flock folders forever.
folderPosition :: String -> (Parties -> Q [Item]) -> Position
folderPosition n g = (contentPosition n g)
  { isFolderPosition = True
  , under = Under [isFolderKind n, isKind Occurrence] (not . insideAFlock)
  , accepts = \k -> isMemberKind k || k == Ghost
  , once = True
  , appears = OnRequest n }

-- | A content slot, with the defaults: under an occurrence, read-only,
-- unordered, everything a note may hold accepted.
contentPosition :: String -> (Parties -> Q [Item]) -> Position
contentPosition n g = Position
  { name = n, isFolderPosition = False
  , under = Under [isKind Occurrence] (const True)
  , modes = [ContentView, DiffView]
  , goal = g, ordered = False, readBack = ReadsNothing
  , draws = WriteProtectedClaimingNothing, appears = Never
  , whenEmpty = KeptWhenEmpty, extent = All, stray = Stays
  , accepts = \k -> isMemberKind k || k == Ghost || isFolderK k || isChange k
  , acceptsClaimingOnly = False
  , once = False, distinct = True, refusesEdits = False }
  where isFolderK (Folder _) = True
        isFolderK _ = False

-- | A goal that is the notes a path leads to from N.
pathGoal :: Path Node Node -> Parties -> Q [Item]
pathGoal path p = map item <$> walk path (noteN p)

noGoal :: Parties -> Q [Item]
noGoal _ = pure []

--------------------------------------------------------------------------
-- Words the positions share.

-- | Whether this headline stands in a flock folder as one of its
-- note's partners, "as such": its viewparent is a flock folder whose
-- viewparent is an occurrence, and the graph warrants it there.
memberAsSuch :: InContext -> Bool
memberAsSuch c = case ancestors c of
  (f : n : _) -> kind (meta f) == Folder (FolderKind "flockFolder")
                 && kind (meta n) == Occurrence
                 && warrantOf (here c) == ByGraph
  _ -> False

-- | Whether a headline stands somewhere below a flock folder.
insideAFlock :: InContext -> Bool
insideAFlock c = any ((== Folder (FolderKind "flockFolder")) . kind . meta) (ancestors c)

-- | Whether the position under H reads its children's claims: an
-- editable occurrence, or a folder that reads back, under one.
readsClaims :: InContext -> Bool
readsClaims c = case positionFor c of
  Just p -> readBack p /= ReadsNothing && ownerEditable
  Nothing -> False
  where
    ownerEditable = case filter ((== Occurrence) . kind . meta) (here c : ancestors c) of
      (o : _) -> editableOccurrence o
      [] -> False

-- | Whether a headline claims to be a member of what it stands under.
claims :: Headline -> Bool
claims = not . noClaim . meta

-- | C4's goal: what a member as such shows of its note: what it
-- contains that the note neither hides nor contains, and that no
-- other note the user owns keeps.
whatAMemberShows :: Parties -> Q [Item]
whatAMemberShows p = case memberM p of
  Nothing -> pure []
  Just m -> map item <$> showsOfNodes m (noteN p)

showsOf :: Node -> Node -> Q [Item]
showsOf m n = map item <$> showsOfNodes m n

showsOfNodes :: Node -> Node -> Q [Node]
showsOfNodes m n = do
  kids <- content m
  hidden <- hides n
  mine <- content n
  filterM (\c -> null <$> keepersElsewhere c m)
          [c | c <- kids, c `notElem` hidden, c `notElem` mine]

-- | The notes other than M, owned by the user, that contain C: who
-- "keeps C elsewhere".
keepersElsewhere :: Node -> Node -> Q [Node]
keepersElsewhere c m = do
  ks <- containers c
  filterM isMine (filter (/= m) ks)

splitEditable :: Parties -> [Node] -> ([Node], [Node])
splitEditable p ms =
  ( [m | m <- ms, gnid m `elem` editableFlockMembers p]
  , [m | m <- ms, gnid m `notElem` editableFlockMembers p] )

hasFollowPartner :: Parties -> Q Bool
hasFollowPartner p = not . null <$> flockMembers (noteN p)

-- | C12's members: the note's followees, then its followers it does
-- not follow (and does not hide), then the indirect partners.
flockMembers :: Node -> Q [Item]
flockMembers n = do
  followees <- follows n
  theirFollowers <- followers n
  hidden <- hides n
  indirect <- walk (upTo 3 (followsP <> followersP)) n
  let direct = followees ++ theirFollowers
      others = [ k | k <- theirFollowers, k `notElem` followees, k `notElem` hidden ]
      further = [ m | m <- indirect, m /= n, m `notElem` direct, m `notElem` hidden ]
  -- Only a followee claims: the folder reads back as the note's
  -- follows ('ReadsAs (ListOf Follows)'), so a follower drawn claiming
  -- would be read back as followed.
  pure (map item followees ++ map unclaimable others ++ map unclaimable further)
  where unclaimable m = (item m) { claimable' = False }

holdsChain :: InContext -> Bool
holdsChain c = not (editableOccurrence (here c)) && case ancestors c of
  (parent : _) -> case kind (meta parent) of
    Folder (FolderKind f) -> f `elem` chainCarryingFolders
    Occurrence -> containerwardChain (viewFacts (meta parent))
    _ -> False
  [] -> False

-- | An occurrence the user may edit.
editableOccurrence :: Headline -> Bool
editableOccurrence h = kind (meta h) == Occurrence && not (writeProtected (meta h))

chainCarryingFolders :: [String]
chainCarryingFolders =
  [ "hiderFolder", "hiddenFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"
  , "hiddenOutsideOfFollowPartnersFolder", "containerFolder", "mentionerFolder" ]

inContentPosition :: InContext -> Bool
inContentPosition c = case ancestors c of
  [] -> True
  (parent : _) -> kind (meta parent) `elem` [Occurrence, Ghost]

-- | A folder NAME under a member of a flock folder: the folder, the
-- member, the flock folder, the note.
underAMemberAsSuch :: String -> Under
underAMemberAsSuch n =
  Under [isFolderKind n, isKind Occurrence, isFolderKind "flockFolder", isKind Occurrence]
        (const True)

warrantOf :: Headline -> Warrant
warrantOf = warrant . viewFacts . meta

isKind :: Kind -> Kind -> Bool
isKind = (==)

isFolderKind :: String -> Kind -> Bool
isFolderKind f = (== Folder (FolderKind f))

isChange :: Kind -> Bool
isChange (Change _) = True
isChange _ = False

-- | A kind that may stand as a folder's member: a note, or a
-- gnid-only viewnode, or a tombstone.
isMemberKind :: Kind -> Bool
isMemberKind k = k `elem` [Occurrence, Unknown, Restricted, Tombstone]

item :: Node -> Item
item n = Item n Nothing True
