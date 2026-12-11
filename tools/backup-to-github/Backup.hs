#!/usr/bin/env runghc
-- | Back up Jeff's code and notes to GitHub WITHOUT disturbing anything.
--
-- Run it ON THE HOST (the skg container has no ssh, so it can't reach
-- GitHub), from the root of the skg checkout:
--
--   runghc tools/backup-to-github/Backup.hs           -- dry run (the default)
--   runghc tools/backup-to-github/Backup.hs --push    -- really push
--
-- A dry run does all the local work and then asks GitHub "would you
-- accept this push?" (git push --dry-run), but sends nothing.
--
-- = The problem
--
-- The notes repos have weeks of uncommitted edits. A normal commit would
-- fix that, but skg's diff view shows "what changed since HEAD", so
-- committing would move HEAD and wipe out the changes not yet reviewed
-- in the diff view.
--
-- = The trick: a "snapshot" commit that no branch points to
--
-- Git keeps three things:
--
--   * the WORKING TREE: the files on disk,
--   * the INDEX (Magit's "staged changes"): git's DRAFT of the next
--     commit, kept in one file, .git/index. It lists EVERY file in
--     the repo, not just changed ones, each with the exact content it
--     will have in the next commit. Right after a commit, the draft
--     equals the commit. Editing a file changes only the disk; the
--     draft keeps the old version until "git add" copies the new one
--     in. "git commit" commits the draft, not the disk; that's why an
--     edit you never "add" isn't committed. "git status" is two
--     comparisons: draft vs HEAD ("to be committed") and disk vs
--     draft ("not staged"),
--   * BRANCHES and HEAD: names that point at commits.
--
-- "git commit" uses all three: it reads the index, makes a commit, and
-- moves the current branch (and so HEAD) to it. We only want the
-- middle step, so we use git's lower-level ("plumbing") commands:
--
--   1. Copy the index to a temporary file, and tell git to use that
--      copy (the environment variable GIT_INDEX_FILE). A commit can
--      only be made from an index, but the real one holds whatever
--      you've staged by hand, and we mustn't disturb that. With a
--      copy, nothing we do touches the real index.
--   2. "git add" into the copy: it now lists the files on disk to back
--      up ('What goes in', below).
--   3. "git write-tree": store that listing in the repo as a tree
--      object and print its hash.
--   4. "git commit-tree": make a commit of that tree whose parent is
--      HEAD, and print its hash. No branch moves. The commit exists,
--      but nothing in this repo refers to it.
--   5. "git push origin +<hash>:refs/heads/backup/latest": create or
--      replace the branch backup/latest ON GITHUB ONLY, pointing at
--      the snapshot. Each run replaces the previous snapshot, so
--      GitHub holds only the newest one, and nothing piles up.
--
-- Afterwards the working tree, the real index, HEAD and every local
-- branch are exactly as they were. The skg server, the diff view and
-- any Claude working in the repo see no change.
--
-- To get a snapshot back: git fetch origin backup/latest, then check
-- out or diff FETCH_HEAD like any commit.
--
-- = What goes in
--
-- From a notes repo (data/jeff/public and the like), only its notes:
-- every .skg file, new, changed or deleted, and the changes to files
-- git already tracks there (OTHER_SKGREPO_DEPENDENCIES.toml, say).
-- From the other repos (the code, data/jeff, my-dot-claude, ...),
-- every file .gitignore does not exclude. From none of them editor
-- leftovers: 'name~' backups, '#name#' autosaves and '.#name' locks
-- (the last would otherwise pass as a note when named '.#x.skg').
--
-- What it removes from GitHub: only the previous backup/latest
-- snapshot, which the new one replaces. It deletes no branch and
-- touches no branch but backup/latest and the code branches below.
--
-- = The code branches
--
-- The code repo also has local branches GitHub has never seen. Those
-- are real commits already, so they get an ordinary push, which only
-- ever adds: GitHub's copy of a branch moves forward to include the
-- new commits, or, if that would lose any commit GitHub has, git
-- refuses to push that branch and says so. No branch is deleted on
-- GitHub, even after it's deleted here ("git push --prune" would do
-- that, but other clones of skg push branches this one lacks, and
-- pruning would delete theirs).
module Main (main) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless)
import Data.Time (Day, getZonedTime, localDay, zonedTimeToLocalTime)
import System.Directory
  (copyFile, doesDirectoryExist, getTemporaryDirectory, removeFile)
import System.Environment (getArgs, getEnvironment)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (CreateProcess (..), proc, readCreateProcess)


------------------------------------------------------------------------
-- * Vocabulary

-- | The folder of a git repo.
type Repo = FilePath

-- | A git object's hash, such as a commit's or a tree's.
type GitId = String

-- | Whether to really push.
data Mode = DryRun | ForReal
  deriving (Eq, Show)

-- | One unit of work, and the name it's reported under.
data Step = Step { stepLabel :: String, stepAction :: IO () }


------------------------------------------------------------------------
-- * What to back up. Edit these lists to change what's covered.

-- | Where the skg code repo is checked out: the folder this is run
-- from. Every other path is relative to it, so the script works
-- wherever the checkout is mounted (/home/ubuntu/host in the
-- container, somewhere else on the host).
skgRoot :: FilePath
skgRoot = "."

-- | A folder only the skg checkout's root has, so we can tell whether
-- we were started in the right place.
landmark :: FilePath
landmark = skgRoot </> "data" </> "jeff"

-- | What a repo's snapshot takes from its working tree ('What goes in',
-- at the top).
data Kind
  = Notes  -- ^ a notes repo: .skg files, and changes to tracked files
  | Whole  -- ^ every file .gitignore does not exclude
  deriving (Eq, Show)

-- | Repos whose working trees, uncommitted changes included, are
-- snapshotted to the backup/latest branch on their own GitHub remote.
--
-- CAUTION: a branch is as visible as its repo. If a repo is public on
-- GitHub, its snapshot is public too, unreviewed edits and all.
-- (data/jeff/public pushes to public-notes-in-skg-format.)
--
-- Left out on purpose:
--
--   * data/claude/*, Claude's graphs. tools/team/push-graphs-to-github*.sh
--     pushes those, and the baroque version checks for private mentions
--     before anything reaches a public repo.
--   * data/from-browser/*/graph and temp/: no GitHub remote yet.
snapshotRepos :: [(Repo, Kind)]
snapshotRepos = [ (skgRoot </> repo, kind) | (repo, kind) <- repos ]
  where
    repos =
      [ (".", Whole)                    -- the skg code: uncommitted edits in
                                        -- skg-system/, heralds/, etc.
      , ("data/jeff", Whole)            -- skgconfig.toml, heralds.hs, and
                                        -- which commit each notes repo is at
      , ("data/jeff/public", Notes)
      , ("data/jeff/deciduous", Notes)
      , ("data/jeff/personal-most", Notes)
      , ("data/jeff/personal-ish", Notes)
      , ("data/jeff/personal-proc", Notes)
      , ("data/jeff/personal-deprecated", Notes)
      , ("data/jeff/RETIRED/mincit", Notes)
      , ("data/jeff/RETIRED/ofiscal", Notes)
      , ("my-dot-claude", Whole)        -- Claude's settings, hooks, memory
      , ("other-projects/docker-typedb-rust", Whole)
      ]

-- | Branches of the code repo to push as they are. Each is a git
-- "refspec", SOURCE:DESTINATION, and a '*' matches any name, so this
-- one pushes EVERY local branch (main included) under its own name.
-- Naming them all, rather than listing some, means a new branch is
-- never missed.
codeBranchRefspecs :: [String]
codeBranchRefspecs = [ "refs/heads/*:refs/heads/*" ]


------------------------------------------------------------------------
-- * Running git

-- | Git ends its output with a newline. A hash needs it gone.
dropTrailingNewlines :: String -> String
dropTrailingNewlines = reverse . dropWhile (== '\n') . reverse

-- | This program's environment, with the given variables added or
-- replaced. (Leaving the old value in as well would make it ambiguous
-- which one git sees.)
overridingEnv :: [(String, String)] -> IO [(String, String)]
overridingEnv extraEnv = do
  inherited <- getEnvironment
  let overridden (name, _) = name `elem` map fst extraEnv
  pure (extraEnv ++ filter (not . overridden) inherited)

-- | Run git in a repo, with some environment variables set for this
-- one command, and return what it prints, without the trailing
-- newline. If git fails, this throws an IOException naming the
-- command; 'attempt' (far below) catches it. Git's messages (stderr)
-- go to the terminal.
gitWithEnv :: [(String, String)] -> Repo -> [String] -> IO String
gitWithEnv extraEnv repo args = do
  environment <- overridingEnv extraEnv
  let command = (proc "git" args) { cwd = Just repo, env = Just environment }
  output <- readCreateProcess command "" -- "": git's standard input is empty
  pure (dropTrailingNewlines output)

-- | Run git in a repo, with no extra environment variables.
git :: Repo -> [String] -> IO String
git = gitWithEnv []

-- | Run git using the given file as its index, instead of the repo's own.
gitWithIndex :: FilePath -> Repo -> [String] -> IO String
gitWithIndex indexFile = gitWithEnv [("GIT_INDEX_FILE", indexFile)]


------------------------------------------------------------------------
-- * A private copy of the index (step 1)

-- | Where the repo's index lives, as an absolute path. Usually
-- <repo>/.git/index, but asking git is safer: in a linked worktree,
-- for instance, it's elsewhere.
indexPath :: Repo -> IO FilePath
indexPath repo =
  git repo ["rev-parse", "--path-format=absolute", "--git-path", "index"]

-- | Make a new empty file in the system's temporary folder, and return
-- its path. 'openTempFile' picks a name not in use and opens it; we
-- only want the name, so we close it at once.
newEmptyTempFile :: String -> IO FilePath
newEmptyTempFile namePattern = do
  folder <- getTemporaryDirectory
  (path, handle) <- openTempFile folder namePattern
  hClose handle
  pure path

-- | Copy the repo's index to a new temporary file, and return the
-- copy's path.
copyIndex :: Repo -> IO FilePath
copyIndex repo = do
  original <- indexPath repo
  copy <- newEmptyTempFile "backup-index"
  copyFile original copy
  pure copy

-- | Run an action with a temporary copy of the repo's index, and delete
-- the copy afterwards, even if the action fails ('bracket' guarantees
-- that).
--
-- Why copy instead of starting from an empty index? Either gives the
-- same snapshot. But the real index remembers each file's size and
-- modification time, so "git add" can skip unchanged files instead of
-- rereading all of them.
withIndexCopy :: Repo -> (FilePath -> IO a) -> IO a
withIndexCopy repo = bracket (copyIndex repo) removeFile


------------------------------------------------------------------------
-- * Making the snapshot commit (steps 2-4)

-- | Editor leftovers, as git "pathspecs" that exclude them wherever they
-- are: 'name~' backups, '#name#' autosaves, '.#name' lock files.
editorLeftovers :: [String]
editorLeftovers =
  [ ":(exclude,glob)**/*~", ":(exclude,glob)**/#*#", ":(exclude,glob)**/.#*" ]

-- | Step 2. Make the index list what to back up ('What goes in', at the
-- top): new, changed and deleted files alike. "--all" takes deletions
-- too; "--update" takes only files the index already lists.
stage :: FilePath -> Repo -> Kind -> IO ()
stage indexFile repo kind = case kind of
  Whole -> add ("--all" : "--" : ":(glob)**" : editorLeftovers)
  Notes -> do
    add ("--update" : "--" : ":(glob)**" : editorLeftovers)
    add ("--all" : "--" : ":(glob)**/*.skg" : editorLeftovers)
  where
    add args = () <$ gitWithIndex indexFile repo ("add" : args)
    -- "() <$" discards git's output (it prints nothing here anyway).

-- | Step 3. Store what the index lists as a tree object in the repo,
-- and return the tree's hash.
writeTree :: FilePath -> Repo -> IO GitId
writeTree indexFile repo = gitWithIndex indexFile repo ["write-tree"]

-- | One field of HEAD's commit, chosen with a git log format code.
headField :: Repo -> String -> IO String
headField repo code = git repo ["log", "-1", "--format=" ++ code, "HEAD"]

-- | A commit needs an author's name and email. Rather than depend on
-- each repo (or the machine) having user.name and user.email set, we
-- reuse whoever made HEAD. Git reads these four environment variables
-- before its config. (Author = who wrote it; committer = who recorded
-- it. Here they're the same person.)
headAuthorIdentity :: Repo -> IO [(String, String)]
headAuthorIdentity repo = do
  name  <- headField repo "%an"   -- %an: author name, in git log's format language
  email <- headField repo "%ae"   -- %ae: author email
  pure [ ("GIT_AUTHOR_NAME", name),  ("GIT_AUTHOR_EMAIL", email)
       , ("GIT_COMMITTER_NAME", name), ("GIT_COMMITTER_EMAIL", email) ]

-- | Step 4. Make a commit of the tree, with HEAD as its parent, and
-- return the commit's hash. Since HEAD is the parent, the snapshot
-- shows as "HEAD plus these changes" in any git tool.
commitOnTopOfHead :: Repo -> GitId -> String -> IO GitId
commitOnTopOfHead repo tree message = do
  identity <- headAuthorIdentity repo
  gitWithEnv identity repo ["commit-tree", tree, "-p", "HEAD", "-m", message]

-- | Steps 1-4 together. Make a commit of what to back up from the
-- repo's working tree, whose parent is HEAD, and return its hash. Moves no
-- branch and leaves the real index alone.
snapshotCommit :: Repo -> Kind -> String -> IO GitId
snapshotCommit repo kind message =
  withIndexCopy repo $ \indexFile -> do
    stage indexFile repo kind
    tree <- writeTree indexFile repo
    commitOnTopOfHead repo tree message

-- | The snapshot commit's message.
snapshotMessage :: Day -> String
snapshotMessage day =
  "Backup snapshot of the working tree, uncommitted changes included, "
  ++ "made " ++ show day ++ " by tools/backup-to-github/Backup.hs"


------------------------------------------------------------------------
-- * Pushing (step 5)

-- | In a dry run, git push gets --dry-run: it talks to GitHub (so wrong
-- credentials or a missing repo show up) but sends nothing.
dryRunFlag :: Mode -> [String]
dryRunFlag DryRun  = ["--dry-run"]
dryRunFlag ForReal = []

-- | Push one refspec to the repo's "origin" remote (GitHub).
push :: Mode -> Repo -> String -> IO ()
push mode repo refspec =
  () <$ git repo (["push"] ++ dryRunFlag mode ++ ["origin", refspec])

-- | The branch each repo's snapshot goes to, on GitHub.
--
-- If this script ever runs from a second clone of the same repo, the
-- two will overwrite each other's snapshot here; give each clone its
-- own name then, such as "backup/laptop/latest".
backupBranch :: String
backupBranch = "backup/latest"

-- | The refspec that sends a snapshot to the backup branch.
--
-- The leading '+' forces the push. Without it GitHub would refuse
-- every run after the first: the new snapshot's parent is HEAD, not
-- the previous snapshot, so it isn't a "fast-forward" of it. Forcing
-- replaces the previous snapshot with the new one.
backupRefspec :: GitId -> String
backupRefspec commit = "+" ++ commit ++ ":refs/heads/" ++ backupBranch


------------------------------------------------------------------------
-- * The steps

-- | Snapshot one repo and push the snapshot.
backUpWorkingTree :: Mode -> Day -> Repo -> Kind -> IO ()
backUpWorkingTree mode day repo kind = do
  commit <- snapshotCommit repo kind (snapshotMessage day)
  push mode repo (backupRefspec commit)
  putStrLn ("  snapshot " ++ commit ++ " -> origin " ++ backupBranch)

-- | Push the code repo's branches as they are.
pushCodeBranches :: Mode -> IO ()
pushCodeBranches mode = mapM_ (push mode skgRoot) codeBranchRefspecs

-- | Everything to do, in order.
allSteps :: Mode -> Day -> [Step]
allSteps mode day =
  Step "push the code branches" (pushCodeBranches mode)
  : [ Step ("snapshot " ++ repo) (backUpWorkingTree mode day repo kind)
    | (repo, kind) <- snapshotRepos ]


------------------------------------------------------------------------
-- * Running the steps, so one failure doesn't stop the rest

-- | Run a step. If git fails, report it and carry on. Return whether
-- it succeeded.
attempt :: Step -> IO Bool
attempt step = do
  putStrLn ("== " ++ stepLabel step)
  outcome <- try (stepAction step)
  case outcome of
    Right () -> pure True
    Left problem -> do
      putStrLn ("  FAILED: " ++ show (problem :: IOException))
      pure False

-- | Run every step, and return the labels of those that failed.
runAll :: [Step] -> IO [String]
runAll steps = do
  succeeded <- mapM attempt steps
  pure [ stepLabel step | (step, False) <- zip steps succeeded ]

-- | Say how it went, and exit with an error code if anything failed.
reportFailures :: [String] -> IO ()
reportFailures [] = putStrLn "\nAll done."
reportFailures failed = do
  putStrLn "\nThese failed (see above for why):"
  mapM_ (putStrLn . ("  " ++)) failed
  exitFailure


------------------------------------------------------------------------
-- * Main

-- | "--push" means really push. Anything else means a dry run.
modeFromArgs :: [String] -> Mode
modeFromArgs args = if "--push" `elem` args then ForReal else DryRun

-- | Today's date on this machine's clock and time zone.
today :: IO Day
today = localDay . zonedTimeToLocalTime <$> getZonedTime

-- | Stop at once, with a message, unless run from the skg checkout's root.
requireSkgRoot :: IO ()
requireSkgRoot = do
  found <- doesDirectoryExist landmark
  unless found $ do
    putStrLn ("No " ++ landmark ++ " here. Run this from the root of the skg checkout.")
    exitFailure

main :: IO ()
main = do
  requireSkgRoot
  mode <- modeFromArgs <$> getArgs
  day <- today
  unless (mode == ForReal) $
    putStrLn "DRY RUN: nothing will reach GitHub. Pass --push to send.\n"
  failed <- runAll (allSteps mode day)
  reportFailures failed
