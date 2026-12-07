-- PURPOSE: Every skg key and ':Skg*' command, and which module and
-- function each one runs. 'M.commands' maps each command name to its
-- module and function, and, for a command that '<localleader>ic' and
-- 'is' may run at each child or sibling ('skg.iterate': its 'iterate'
-- is set); 'M.content_view_bindings' maps each
-- '<localleader>' key of a view to a command name, and
-- 'M.file_bindings' and 'M.report_bindings' do so for '.skg' files
-- and report buffers. 'define_ex_commands' (called from
-- plugin/skg.lua) makes the ':Skg*' commands; 'attach_content_view'
-- (called from skg.buffer) binds a view's keys; 'invoke' runs a
-- command, through 'call_showing_refusal', which shows a refusal as
-- one line. What each command does is its module's. The few commands
-- not in 'M.commands' (':SkgInit', ':SkgReload', ':SkgConnection*')
-- are plugin/skg.lua's.
--
-- The Lua port of elisp/skg-keymaps-and-aliases.el, translated per
-- the keybinding scheme of 'docs/nvim-client-deviations.org',
-- "Input model":
--   ':w' saves (BufWriteCmd, wired in skg.buffer); '<localleader>'
--   plays the C-c prefix with the same mnemonic letters; where Emacs
--   ended a chord with RET the letter doubles (C-c g RET ->
--   <localleader>gg); capitals stay capital; delete (C-c backspace)
--   is <localleader>dd, recursive <localleader>dR; id-next/prev also
--   ride the ]i / [i motions; '^' toggles line start <-> title start
--   (the C-a toggle); C-c C-o is <localleader><C-o>, and in views and
--   reports nvim-orgmode's open-at-point key runs it too, as C-c C-o
--   shadows org's there ('wrap_org_open_at_point'); and every command
--   is an :Skg* Ex command.
--
-- Commands resolve their modules lazily (at keypress), so loading
-- this module loads none of them; 'tests/nvim/keymaps_spec.lua'
-- checks that every entry of 'M.commands' resolves. The elisp
-- alias/completion-predicate machinery has no analog here: the Ex
-- command names are the public names.

local M = {}

---One entry per user-facing command: the Ex name, the module and
---function that implement it, and its description.
---@type table<string, {module: string, fn: string, desc: string, pass_buf: boolean|nil, iterate: boolean|nil, takes_command_name: boolean|nil}>
M.commands = {
  Save = { module = 'skg.save', fn = 'request_save_buffer',
           desc = 'Save the view; the server rebuilds it' },
  ShowUnsavedChanges = { module = 'skg.recovery', fn = 'show_unsaved_changes',
                         desc = 'Archive this view baseline and unsaved text' },
  Delete = { module = 'skg.metadata', fn = 'delete',
             desc = 'Mark the node at point for deletion',
             iterate = true },
  DeleteRecursive = { module = 'skg.metadata', fn = 'delete_recursive',
                      desc = 'Mark the node and its descendants for deletion',
                      iterate = true },
  StripAttribution = { module = 'skg.metadata', fn = 'strip_attribution',
                       desc = 'Ask the next save to remove the attribution of the follower at point',
                       iterate = true },
  DeleteReferencesToAbsentNode = { module = 'skg.delete_references_to_absent_node',
                                   fn = 'delete_references_to_absent_node',
                                   desc = 'Remove owned references to the unknown viewnode at point' },
  Search = { module = 'skg.text_search', fn = 'search',
             desc = 'Text search: literal hits, then pattern hits; no body, no long titles' },
  SearchInteractive = { module = 'skg.text_search', fn = 'search_interactive',
                        desc = 'Text search choosing r/b/t/n options' },
  SearchMakeLink = { module = 'skg.search_make_link', fn = 'search_make_link',
                     desc = 'Search, pick a result, insert a link to it' },
  Define = { module = 'skg.define', fn = 'define',
             desc = 'Go to where the docs define a term' },
  GotoMostFocused = { module = 'skg.id_search', fn = 'goto_most_focused',
                      desc = 'Go to the id at point where a view shows it nearest a root' },
  GotoMostFocusedAndCloseThis = {
    module = 'skg.id_search', fn = 'goto_most_focused_and_close_this',
    desc = 'Goto most focused, closing the buffer left behind' },
  GotoLeastFocused = { module = 'skg.id_search', fn = 'goto_least_focused',
                       desc = 'Go to the id at point where a view shows it farthest from a root' },
  GotoAsRoot = { module = 'skg.id_search', fn = 'goto_as_root',
                 desc = 'Go to a view with the id at point as a root, opening one if none has' },
  GotoAsRootAndCloseThis = {
    module = 'skg.id_search', fn = 'goto_as_root_and_close_this',
    desc = 'Goto as root, closing the buffer left behind' },
  GotoBiggestBranch = { module = 'skg.modify_graph', fn = 'goto_biggest_branch',
                        desc = 'Jump to the biggest sibling/child branch' },
  GotoById = { module = 'skg.id_search', fn = 'goto_by_id',
               desc = 'Open a view of a literal UUID' },
  GotoByIdAsRoot = { module = 'skg.id_search', fn = 'goto_by_id_as_root',
                     desc = 'Open a view rooted at a literal UUID' },
  GotoByIdAndCloseThis = { module = 'skg.id_search', fn = 'goto_by_id_and_close_this',
                           desc = 'Goto by id, closing the buffer left behind' },
  DiredGoto = { module = 'skg.dired_goto', fn = 'dired_goto',
                desc = "In netrw or oil, open the node whose .skg file is on this line" },
  DiredGotoAndCloseThis = { module = 'skg.dired_goto', fn = 'dired_goto_and_close_this',
                            desc = 'Dired goto, closing the listing left behind' },
  DiredGotoAsRoot = { module = 'skg.dired_goto', fn = 'dired_goto_as_root',
                      desc = "In netrw or oil, go to a view rooted at the node whose .skg file is on this line" },
  DiredGotoAsRootAndCloseThis = {
    module = 'skg.dired_goto', fn = 'dired_goto_as_root_and_close_this',
    desc = 'Dired goto as root, closing the listing left behind' },
  GotoViewnodeId = { module = 'skg.id_search', fn = 'goto_viewnode_id',
                     desc = 'Jump to the headline a message names by its viewnode ID' },
  GotoInGit = { module = 'skg.goto_git', fn = 'goto_in_git',
                desc = "Open a git status view of the node's file" },
  GotoInGitAndCloseThis = { module = 'skg.goto_git', fn = 'goto_in_git_and_close_this',
                            desc = 'Goto in git, closing the buffer left behind' },
  GotoInGitParent = { module = 'skg.goto_git', fn = 'goto_in_git_parent',
                      desc = "Open a git view of the parent's file at this id" },
  GotoInGitParentAndCloseThis = { module = 'skg.goto_git',
                                  fn = 'goto_in_git_parent_and_close_this',
                                  desc = 'Goto in git parent, closing this buffer' },
  ShowFolderOfAliases = { module = 'skg.views', fn = 'show_folderOf_aliases',
                            desc = 'Request the alias folder',
                            iterate = true },
  ShowFolderOfHides = { module = 'skg.views', fn = 'show_folderOf_hides',
                          desc = 'Request the hide folders',
                          iterate = true },
  ShowFolderOfContainers = { module = 'skg.views', fn = 'show_folderOf_containers',
                             desc = 'Request the container folder',
                             iterate = true },
  ShowFolderOfMentioners = { module = 'skg.views', fn = 'show_folderOf_mentioners',
                             desc = 'Request the mentioner folder',
                             iterate = true },
  ShowFolderOfFlags = { module = 'skg.views', fn = 'show_folderOf_flags',
                             desc = 'Request the flags folder',
                             iterate = true },
  ShowFoldersOfFlock = { module = 'skg.views',
                                  fn = 'show_foldersOf_flock',
                                  desc = "Request the flock's folders: flock, then mirrored content",
                                  iterate = true },
  RequestEditable = { module = 'skg.views', fn = 'request_editable_view',
                    desc = 'Make this the editable view of its node',
                    iterate = true },
  RequestWriteProtected = { module = 'skg.views', fn = 'request_write_protected',
                            desc = 'Request this view of its node write-protected',
                            iterate = true },
  RequestWriteProtectedRecursive = { module = 'skg.views',
                                     fn = 'request_write_protected_recursive',
                                     desc = 'Request this view and its content write-protected',
                                     iterate = true },
  RequestMerge = { module = 'skg.metadata', fn = 'request_merge',
                      desc = 'Request merging another node into this one' },
  RestoreDeletedNode = { module = 'skg.restore_requests', fn = 'restore_deleted_node',
                         desc = 'Request writing back this deleted node (diff view)',
                         iterate = true },
  RestoreRemovedMembership = { module = 'skg.restore_requests', fn = 'restore_removed_membership',
                               desc = 'Request re-adding this removed membership (diff view)',
                               iterate = true },
  RequestRepo = { module = 'skg.request_repo', fn = 'request_repo',
                desc = "Change the node's repo (in-buffer; save applies)",
                iterate = true },
  RequestRepoRecursive = { module = 'skg.request_repo', fn = 'request_repo_recursive',
                         desc = 'Change repo here and in matching descendants',
                         iterate = true },
  RequestRelRepo = { module = 'skg.relRepo_info', fn = 'request_relRepo',
                 desc = 'Request the relRepo of the relationship at point' },
  RequestRelRepoRecursive = { module = 'skg.relRepo_info', fn = 'request_relRepo_recursive',
                          desc = 'Request a relRepo for each relationship of a kind in the subtree' },
  Detach = { module = 'skg.detach_attach', fn = 'detach',
             desc = "Write noClaim: the save takes it out of its parent's list",
             iterate = true },
  Attach = { module = 'skg.detach_attach', fn = 'attach',
             desc = "Remove noClaim: the save puts it in its parent's list",
             iterate = true },
  RequestFlagSearchMatching = { module = 'skg.flag_state', fn = 'request_flag_search_matching',
                                desc = 'Stage search matching for this node' },
  RequestFlagSearchMatchingRecursive = { module = 'skg.flag_state',
                                         fn = 'request_flag_search_matching_recursive',
                                         desc = 'Stage search matching through true content' },
  ReplaceLinkWithContent = { module = 'skg.modify_graph', fn = 'replace_link_with_content',
                             desc = 'Turn the link at point into content (saves)' },
  FollowEmpty = { module = 'skg.follow_empty', fn = 'follow_empty',
                desc = "Follow the node at point taking none of its content, and show the follower" },
  ReplaceContentWithLink = { module = 'skg.modify_graph', fn = 'replace_content_with_link',
                             desc = 'Turn the branch at point into a link (saves)' },
  DiffViewOpen = { module = 'skg.diff_view', fn = 'diffView_open',
                   desc = 'Open the diff view: every change since the last commits' },
  DiffViewOpenUnprocessed = { module = 'skg.diff_view', fn = 'diffView_open_unprocessed',
                   desc = 'Open the diff view over the unprocessed changes only' },
  DiffViewOpenOwningSide = { module = 'skg.diff_view', fn = 'diffView_open_owning_side',
                   desc = 'Open the diff view over the owning side of each change' },
  DiffViewOpenUnprocessedOwningSide = { module = 'skg.diff_view',
                   fn = 'diffView_open_unprocessed_owning_side',
                   desc = 'Open the diff view over the owning side of each unprocessed change' },
  DiffViewTransformView = { module = 'skg.extend_diff_view', fn = 'diffView_transform_view',
                   desc = 'Show this view as a diff: the changes since the last commits of the nodes it draws, keeping its roots' },
  ViewNewEmpty = { module = 'skg.view_new_empty', fn = 'view_new_empty',
                   desc = 'Open a blank view in which to create new nodes' },
  HeraldsToggle = { module = 'skg.heralds', fn = 'toggle',
                    desc = 'Toggle herald display of metadata', pass_buf = true },
  ToggleFollowDedupOverlay = {
    module = 'skg.follow_dedup', fn = 'toggle',
    desc = "Toggle covering what flock-folder members restate", pass_buf = true },
  ToggleRainbowHeadlines = {
    module = 'skg.heralds', fn = 'toggle_rainbow_headlines',
    desc = 'Toggle the headline colors in every view' },
  ToggleRepoOverlayOnLinks = {
    module = 'skg.link_annotations', fn = 'toggle_repo_overlay',
    desc = 'Toggle repo suffixes on Skg links', pass_buf = true },
  RestrictRepoSet = { module = 'skg.repo_sets', fn = 'restrict_repo_set',
                     desc = 'Switch the skgrepo restriction of display and search' },
  ViewMetadata = { module = 'skg.sexpr_edit', fn = 'view_metadata',
                   desc = "Edit the node's metadata as an org tree" },
  ViewAncestry = { module = 'skg.view_ancestry', fn = 'view_ancestry',
                   desc = 'Show only the outline ancestry of point' },
  CyclePerspective = { module = 'skg.perspective',
                       fn = 'cycle_perspective',
                       desc = "Show this view from the next perspective" },
  OrgBodyToggle = { module = 'skg.folds', fn = 'org_body_toggle',
                    desc = "Hide or show the body of the headline at point",
                    iterate = true },
  ReadableIdsToggle = { module = 'skg.readable_ids', fn = 'toggle',
                        desc = 'Toggle shortened, title-annotated UUIDs' },
  ReadableIdsRefresh = { module = 'skg.readable_ids', fn = 'refresh',
                         desc = 'Forget the cached titles and annotate the IDs again' },
  ViewLinkstack = { module = 'skg.linkstack', fn = 'view_linkstack',
                  desc = 'View and edit the linkstack' },
  ViewWithoutMetadata = { module = 'skg.metadata', fn = 'view_without_metadata',
                          desc = 'Copy the selection, metadata stripped, to a new buffer' },
  DescribeAtPoint = { module = 'skg.describe_heralds', fn = 'describe_at_point',
                      desc = 'Say what the headline at point and each of its heralds mean' },
  IterateOverChildren = { module = 'skg.iterate', fn = 'iterate_over_children',
                          desc = 'Run the next command, or the one named, at each child',
                          takes_command_name = true },
  IterateOverSiblings = { module = 'skg.iterate', fn = 'iterate_over_siblings',
                          desc = 'Run the next command, or the one named, at each sibling',
                          takes_command_name = true },
  NextId = { module = 'skg.id_search', fn = 'next_id',
             desc = 'Hop to the next id (metadata or inline link)' },
  PrevId = { module = 'skg.id_search', fn = 'prev_id',
             desc = 'Hop to the previous id' },
  PushId = { module = 'skg.linkstack', fn = 'push_id',
             desc = 'Push a link to the node at point onto the linkstack' },
  PushAncestry = { module = 'skg.push_ancestry', fn = 'push_ancestry',
                   desc = 'Push the chain of notes from the top of the view to the node at point onto the linkstack' },
  PasteId = { module = 'skg.linkstack', fn = 'paste_id',
              desc = 'Insert the top-of-stack id at the cursor' },
  PasteLink = { module = 'skg.linkstack', fn = 'paste_link',
                desc = 'Insert a link to the top-of-stack node' },
  PasteNode = { module = 'skg.linkstack', fn = 'paste_node',
                desc = 'Insert a write-protected view of the top-of-stack node' },
  PopId = { module = 'skg.linkstack', fn = 'pop_id',
            desc = 'Paste the top-of-stack id and pop it' },
  PopLink = { module = 'skg.linkstack', fn = 'pop_link',
              desc = 'Paste a link to the top-of-stack node and pop it' },
  PopNode = { module = 'skg.linkstack', fn = 'pop_node',
              desc = 'Paste the top-of-stack node and pop it' },
  MarkNodeProcessed = { module = 'skg.processed', fn = 'mark_node_processed',
    desc = 'Mark the node at point (its own leaves, not its relationship) processed, and save',
    iterate = true },
  MarkNodeProcessedContentward = { module = 'skg.processed', fn = 'mark_node_processed_contentward',
    desc = "Mark the node of every headline in the subtree, and new nodes reached contentward in the graph, processed, and save",
    iterate = true },
  MarkNodeProcessedOutward = { module = 'skg.processed', fn = 'mark_node_processed_outward',
    desc = "Mark the node of every headline in the subtree, and new nodes reached along every relationship they record, processed, and save",
    iterate = true },
  MarkNodeUnprocessed = { module = 'skg.processed', fn = 'mark_node_unprocessed',
    desc = 'Mark the node at point (its own leaves, not its relationship) unprocessed, and save',
    iterate = true },
  MarkNodeUnprocessedContentward = { module = 'skg.processed', fn = 'mark_node_unprocessed_contentward',
    desc = "Mark the node of every headline in the subtree, and new nodes reached contentward in the graph, unprocessed, and save",
    iterate = true },
  MarkNodeUnprocessedOutward = { module = 'skg.processed', fn = 'mark_node_unprocessed_outward',
    desc = "Mark the node of every headline in the subtree, and new nodes reached along every relationship they record, unprocessed, and save",
    iterate = true },
  MarkRelProcessed = { module = 'skg.processed', fn = 'mark_rel_processed',
    desc = 'Mark the relationship of the headline at point to its viewparent processed, and save',
    iterate = true },
  MarkRelProcessedContentward = { module = 'skg.processed', fn = 'mark_rel_processed_contentward',
    desc = "Mark every headline's relationship to its viewparent in the subtree, and new nodes reached contentward in the graph, processed, and save",
    iterate = true },
  MarkRelProcessedOutward = { module = 'skg.processed', fn = 'mark_rel_processed_outward',
    desc = "Mark every headline's relationship to its viewparent in the subtree, and new nodes reached along every relationship they record, processed, and save",
    iterate = true },
  MarkRelUnprocessed = { module = 'skg.processed', fn = 'mark_rel_unprocessed',
    desc = 'Mark the relationship of the headline at point to its viewparent unprocessed, and save',
    iterate = true },
  MarkRelUnprocessedContentward = { module = 'skg.processed', fn = 'mark_rel_unprocessed_contentward',
    desc = "Mark every headline's relationship to its viewparent in the subtree, and new nodes reached contentward in the graph, unprocessed, and save",
    iterate = true },
  MarkRelUnprocessedOutward = { module = 'skg.processed', fn = 'mark_rel_unprocessed_outward',
    desc = "Mark every headline's relationship to its viewparent in the subtree, and new nodes reached along every relationship they record, unprocessed, and save",
    iterate = true },
  MarkBothProcessed = { module = 'skg.processed', fn = 'mark_both_processed',
    desc = 'Mark the node at point and its relationship to its viewparent processed, and save',
    iterate = true },
  MarkBothProcessedContentward = { module = 'skg.processed', fn = 'mark_both_processed_contentward',
    desc = "Mark the node and relationship of every headline in the subtree, and new nodes reached contentward in the graph, processed, and save",
    iterate = true },
  MarkBothProcessedOutward = { module = 'skg.processed', fn = 'mark_both_processed_outward',
    desc = "Mark the node and relationship of every headline in the subtree, and new nodes reached along every relationship they record, processed, and save",
    iterate = true },
  MarkBothUnprocessed = { module = 'skg.processed', fn = 'mark_both_unprocessed',
    desc = 'Mark the node at point and its relationship to its viewparent unprocessed, and save',
    iterate = true },
  MarkBothUnprocessedContentward = { module = 'skg.processed', fn = 'mark_both_unprocessed_contentward',
    desc = "Mark the node and relationship of every headline in the subtree, and new nodes reached contentward in the graph, unprocessed, and save",
    iterate = true },
  MarkBothUnprocessedOutward = { module = 'skg.processed', fn = 'mark_both_unprocessed_outward',
    desc = "Mark the node and relationship of every headline in the subtree, and new nodes reached along every relationship they record, unprocessed, and save",
    iterate = true },
  MarkHomeSkgrepoMoveProcessed = { module = 'skg.processed', fn = 'mark_homeSkgrepo_move_processed',
    desc = "Mark the node's home-skgrepo move processed, and save",
    iterate = true },
  MarkHomeSkgrepoMoveProcessedRecursive = { module = 'skg.processed', fn = 'mark_homeSkgrepo_move_processed_recursive',
    desc = "Mark the node's home-skgrepo move and every move like it in the subtree processed, and save",
    iterate = true },
  MarkHomeSkgrepoMoveUnprocessed = { module = 'skg.processed', fn = 'mark_homeSkgrepo_move_unprocessed',
    desc = "Mark the node's home-skgrepo move unprocessed, and save",
    iterate = true },
  MarkHomeSkgrepoMoveUnprocessedRecursive = { module = 'skg.processed', fn = 'mark_homeSkgrepo_move_unprocessed_recursive',
    desc = "Mark the node's home-skgrepo move and every move like it in the subtree unprocessed, and save",
    iterate = true },
  DiffViewExtend = {
    module = 'skg.extend_diff_view',
    fn = 'diffView_extend',
    desc = 'Extend this diff-view buffer to the changes it does not show, appending roots as needed' },
  MarkReplySwathsProcessed = { module = 'skg.mark_reply_swaths', fn = 'mark_reply_swaths_processed',
    desc = 'Mark processed every new note homed in one skgrepo that follows a note homed in another, with its new content homed there too, recursively' },
  StageAndCommit = { module = 'skg.stage_and_commit', fn = 'stage_and_commit',
                     desc = 'Commit every node whose changes are all processed, except one that needs a node whose changes are not' },
  StageAndCommitEverything = { module = 'skg.stage_and_commit', fn = 'stage_and_commit_everything',
                     desc = 'Commit every changed node, processed or not, asking first when some is not processed' },
  CommitMessageSend = { module = 'skg.stage_and_commit', fn = 'commit_message_send',
                        desc = 'In the commit-message buffer: commit, with its text as the message' },
  CommitMessageCancel = { module = 'skg.stage_and_commit', fn = 'commit_message_cancel',
                          desc = 'In the commit-message buffer: cancel the commit' },
  DiffViewGotoNextChange = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_next_change',
    desc = 'Move to the next headline with change facts, skipping a ☮ member of an (other files) folder' },
  DiffViewGotoNextUnprocessedChange = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_next_unprocessed_change',
    desc = 'Move to the next unprocessed headline with change facts, skipping a ☮ member of an (other files) folder' },
  DiffViewGotoNextProcessedChange = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_next_processed_change',
    desc = 'Move to the next processed headline with change facts, skipping a ☮ member of an (other files) folder' },
  DiffViewGotoPreviousChange = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_previous_change',
    desc = 'Move to the previous headline with change facts, skipping a ☮ member of an (other files) folder' },
  DiffViewGotoPreviousUnprocessedChange = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_previous_unprocessed_change',
    desc = 'Move to the previous unprocessed headline with change facts, skipping a ☮ member of an (other files) folder' },
  DiffViewGotoPreviousProcessedChange = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_previous_processed_change',
    desc = 'Move to the previous processed headline with change facts, skipping a ☮ member of an (other files) folder' },
  DiffViewGotoNextChangeAnywhere = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_next_change_anywhere',
    desc = 'Move to the next headline with change facts, anywhere' },
  DiffViewGotoNextUnprocessedChangeAnywhere = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_next_unprocessed_change_anywhere',
    desc = 'Move to the next unprocessed headline with change facts, anywhere' },
  DiffViewGotoNextProcessedChangeAnywhere = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_next_processed_change_anywhere',
    desc = 'Move to the next processed headline with change facts, anywhere' },
  DiffViewGotoPreviousChangeAnywhere = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_previous_change_anywhere',
    desc = 'Move to the previous headline with change facts, anywhere' },
  DiffViewGotoPreviousUnprocessedChangeAnywhere = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_previous_unprocessed_change_anywhere',
    desc = 'Move to the previous unprocessed headline with change facts, anywhere' },
  DiffViewGotoPreviousProcessedChangeAnywhere = { module = 'skg.diff_view_motions',
    fn = 'diffView_goto_previous_processed_change_anywhere',
    desc = 'Move to the previous processed headline with change facts, anywhere' },
  InvestigateUnknownNode = { module = 'skg.investigate_unknown_node',
                             fn = 'investigate_unknown_node',
                             desc = 'Show what git history says about an unknown graphnode' },
  ExportToOrg = { module = 'skg.export_org', fn = 'export_some_to_org',
                  desc = 'Export to plain .org files under a chosen skgrepo restriction' },
  ImportMdAndOrg = { module = 'skg.import_md_and_org', fn = 'import_md_and_org',
                     desc = 'Preview and import Markdown/Org into an owned repo' },
  RerenderAllViews = { module = 'skg.rerender_all_views', fn = 'request_rerender_all_views',
                       desc = 'Rerender every open view that holds no unsaved edits' },
  RebuildSessionLifetimeStores = { module = 'skg.misc_requests', fn = 'rebuild_session_lifetime_stores',
                 desc = 'Reload the config; rebuild the graph and Tantivy from the .skg files' },
  StripBodyWhitespace = { module = 'skg.misc_requests',
                          fn = 'strip_trailing_whitespace_from_bodies',
                          desc = 'Strip trailing whitespace from every body on disk' },
  CloseAllSkgBuffers = { module = 'skg.buffer', fn = 'close_all_skg_buffers',
                         desc = 'Kill every skg view buffer' },
  ListRepoSets = { module = 'skg.repo_sets', fn = 'list_repo_sets',
                     desc = 'List the skgrepo restrictions the config offers' },
  ShowSkgrepoRestriction = { module = 'skg.repo_sets', fn = 'show_skgrepo_restriction',
                             desc = 'Echo the skgrepo restriction' },
  ViewRepoList = { module = 'skg.picker', fn = 'view_repo_list',
                     desc = 'List configured repos and their paths' },
  BeginningOfLine = { module = 'skg.metadata', fn = 'beginning_of_line',
                      desc = 'Toggle between line start and title start' },
  ZippyMode = { module = 'skg.zippy', fn = 'toggle',
                desc = 'Toggle zippy: in skg buffers, typing K runs what <localleader>K runs' },
  ZippyExit = { module = 'skg.zippy', fn = 'exit',
                desc = 'Leave zippy, in every skg buffer' },
}

---REFUSAL, what a command's 'error ()' raised, as the one line the
---user sees: its text without the "FILE:LINE: " prefixes 'error ()'
---adds when its level is not 0, one for each time it was raised again.
---@param refusal any
---@return string
function M.refusal_line (refusal)
  local text, stripped = tostring(refusal), 1
  while stripped > 0 do
    text, stripped = text:gsub('^%S-%.lua:%d+: ', '', 1) end
  return text
end

---Call FN with ARGUMENT. A refusal, an 'error ()' FN raises, is shown
---as one line at error level (M.refusal_line), as Emacs shows a
---'user-error', not as a Lua error with its traceback. Every key and
---':Skg*' command calls its function through this.
---@param fn function
---@param argument any|nil
---@return any what FN returns, or nil after a refusal
function M.call_showing_refusal (fn, argument)
  local succeeded, result = pcall(fn, argument)
  if not succeeded then
    vim.notify(M.refusal_line(result), vim.log.levels.ERROR)
    return nil end
  return result
end

---Invoke command NAME, resolving its module lazily, through
---M.call_showing_refusal. ARGUMENT, a command name, is passed on to a
---command that takes one ('takes_command_name').
---@param name string a key of M.commands
---@param argument string|nil
function M.invoke (name, argument)
  local spec = M.commands[name]
  if not spec then error('skg: unknown command ' .. name) end
  local ok, module = pcall(require, spec.module)
  if not ok then
    vim.notify(M.refusal_line(module), vim.log.levels.ERROR)
    return end
  local fn = module[spec.fn]
  if not fn then
    vim.notify(string.format('skg: %s.%s is missing',
                             spec.module, spec.fn))
    return end
  return M.call_showing_refusal(
    fn, (spec.pass_buf and 0) or (spec.takes_command_name and argument)
          or nil)
end

---Define every :Skg* Ex command. Called once from plugin/skg.lua. A
---command that takes a command name ('takes_command_name') takes it
---as an optional argument, completed from the commands it runs.
function M.define_ex_commands ()
  for name, spec in pairs(M.commands) do
    if spec.takes_command_name then
      vim.api.nvim_create_user_command('Skg' .. name, function (opts)
        M.invoke(name, opts.args ~= '' and opts.args or nil)
      end, { desc = spec.desc, nargs = '?',
             complete = function ()
               return require('skg.iterate').iterable_command_names() end })
    else
      vim.api.nvim_create_user_command('Skg' .. name, function ()
        M.invoke(name)
      end, { desc = spec.desc })
    end
  end
end

---The content-view keybindings: {lhs, command-name} pairs under
---<localleader>. The single source of truth for the C-c chord
---translations; docs/COMMANDS-nvim.org mirrors it, and where they
---disagree this table wins.
M.content_view_bindings = {
  { 'dd', 'Delete' },                    -- C-c <backspace>
  { 'dR', 'DeleteRecursive' },           -- C-u C-c <backspace>
  { 'ff', 'Search' },                    -- C-c f RET
  { 'fi', 'SearchInteractive' },         -- C-c f i
  { 'fl', 'SearchMakeLink' },            -- C-c f l
  { 'hd', 'Define' },                    -- C-c h d
  { 'gg', 'GotoMostFocused' },           -- C-c g RET
  { '<C-o>', 'GotoMostFocused' },        -- C-c C-o; after gg, which messages name
  { 'GG', 'GotoMostFocusedAndCloseThis' }, -- C-c G RET
  { 'gl', 'GotoLeastFocused' },          -- C-c g l
  { 'gr', 'GotoAsRoot' },                -- C-c g r
  { 'Gr', 'GotoAsRootAndCloseThis' },    -- C-c G r
  { 'gb', 'GotoBiggestBranch' },         -- C-c g b
  { 'gi', 'GotoById' },                  -- C-c g i
  { 'gI', 'GotoByIdAsRoot' },            -- C-c g I
  { 'Gi', 'GotoByIdAndCloseThis' },      -- C-c G i
  { 'gm', 'GotoInGit' },                 -- C-c g m
  { 'Gm', 'GotoInGitAndCloseThis' },     -- C-c G m
  { 'gM', 'GotoInGitParent' },           -- C-c g M
  { 'GM', 'GotoInGitParentAndCloseThis' }, -- C-c G M
  { 'gv', 'GotoViewnodeId' },            -- C-c g v
  { 'la', 'ShowFolderOfAliases' },       -- C-c l a
  { 'lh', 'ShowFolderOfHides' }, -- C-c l h
  { 'lp', 'ShowFolderOfFlags' },         -- C-c l p
  { 'lc', 'ShowFolderOfContainers' },    -- C-c l c
  { 'lm', 'ShowFolderOfMentioners' },    -- C-c l m
  { 'lf', 'ShowFoldersOfFlock' },          -- C-c l f
  { 'se', 'RequestEditable' },             -- C-c s e
  { 'sw', 'RequestWriteProtected' },     -- C-c s w
  { 'sW', 'RequestWriteProtectedRecursive' }, -- C-c s W
  { 'sm', 'RequestMerge' },           -- C-c s m
  { 'sn', 'RestoreDeletedNode' },        -- C-c s n
  { 'sl', 'RestoreRemovedMembership' },  -- C-c s l
  { 'ss', 'RequestRepo' },                 -- C-c s s
  { 'sS', 'RequestRepoRecursive' },        -- C-c s S
  { 'sr', 'RequestRelRepo' },                -- C-c s r
  { 'sR', 'RequestRelRepoRecursive' },       -- C-c s R
  { 'st', 'Detach' },                    -- C-c s t
  { 'sa', 'Attach' },                    -- C-c s a
  { 'de', 'DiffViewExtend' },            -- C-c d e
  { 'ncc', 'DiffViewGotoNextChange' },            -- C-c n c c
  { 'ncu', 'DiffViewGotoNextUnprocessedChange' },     -- C-c n c u
  { 'ncp', 'DiffViewGotoNextProcessedChange' },       -- C-c n c p
  { 'pcc', 'DiffViewGotoPreviousChange' },        -- C-c p c c
  { 'pcu', 'DiffViewGotoPreviousUnprocessedChange' }, -- C-c p c u
  { 'pcp', 'DiffViewGotoPreviousProcessedChange' },   -- C-c p c p
  { 'ncC', 'DiffViewGotoNextChangeAnywhere' },            -- C-c n c C
  { 'ncU', 'DiffViewGotoNextUnprocessedChangeAnywhere' }, -- C-c n c U
  { 'ncP', 'DiffViewGotoNextProcessedChangeAnywhere' },   -- C-c n c P
  { 'pcC', 'DiffViewGotoPreviousChangeAnywhere' },        -- C-c p c C
  { 'pcU', 'DiffViewGotoPreviousUnprocessedChangeAnywhere' }, -- C-c p c U
  { 'pcP', 'DiffViewGotoPreviousProcessedChangeAnywhere' },   -- C-c p c P
  { 'sx', 'RequestFlagSearchMatching' },
  { 'sX', 'RequestFlagSearchMatchingRecursive' },
  { 'mnp', 'MarkNodeProcessed' },                   -- C-c m n p
  { 'mnP', 'MarkNodeProcessedContentward' },        -- C-u C-c m n p
  { 'Mnp', 'MarkNodeProcessedOutward' },            -- C-u C-u C-c m n p
  { 'mnu', 'MarkNodeUnprocessed' },                 -- C-c m n u
  { 'mnU', 'MarkNodeUnprocessedContentward' },      -- C-u C-c m n u
  { 'Mnu', 'MarkNodeUnprocessedOutward' },          -- C-u C-u C-c m n u
  { 'mrp', 'MarkRelProcessed' },                    -- C-c m r p
  { 'mrP', 'MarkRelProcessedContentward' },         -- C-u C-c m r p
  { 'Mrp', 'MarkRelProcessedOutward' },             -- C-u C-u C-c m r p
  { 'mru', 'MarkRelUnprocessed' },                  -- C-c m r u
  { 'mrU', 'MarkRelUnprocessedContentward' },       -- C-u C-c m r u
  { 'Mru', 'MarkRelUnprocessedOutward' },           -- C-u C-u C-c m r u
  { 'mbp', 'MarkBothProcessed' },                   -- C-c m b p
  { 'mbP', 'MarkBothProcessedContentward' },        -- C-u C-c m b p
  { 'Mbp', 'MarkBothProcessedOutward' },            -- C-u C-u C-c m b p
  { 'mbu', 'MarkBothUnprocessed' },                 -- C-c m b u
  { 'mbU', 'MarkBothUnprocessedContentward' },      -- C-u C-c m b u
  { 'Mbu', 'MarkBothUnprocessedOutward' },          -- C-u C-u C-c m b u
  { 'mmp', 'MarkHomeSkgrepoMoveProcessed' },        -- C-c m m p
  { 'mmP', 'MarkHomeSkgrepoMoveProcessedRecursive' }, -- C-u C-c m m p
  { 'mmu', 'MarkHomeSkgrepoMoveUnprocessed' },      -- C-c m m u
  { 'mmU', 'MarkHomeSkgrepoMoveUnprocessedRecursive' }, -- C-u C-c m m u
  { 'Mmp', 'MarkHomeSkgrepoMoveProcessedRecursive' }, -- C-u C-u C-c m m p
  { 'Mmu', 'MarkHomeSkgrepoMoveUnprocessedRecursive' }, -- C-u C-u C-c m m u
  { 'ms', 'MarkReplySwathsProcessed' },     -- C-c m s
  { 'mc', 'ReplaceLinkWithContent' },    -- C-c m c
  { 'mf', 'FollowEmpty' },                 -- C-c m f
  { 'ml', 'ReplaceContentWithLink' },    -- C-c m l
  { 'vb', 'OrgBodyToggle' },             -- C-c v b
  { 'vr', 'ToggleRainbowHeadlines' },    -- C-c v r
  { 'vd', 'DiffViewTransformView' },     -- C-c v d
  { 'vDA', 'DiffViewOpen' },             -- C-c v D A
  { 'vDa', 'DiffViewOpenOwningSide' },   -- C-c v D a
  { 'vDU', 'DiffViewOpenUnprocessed' },  -- C-c v D U
  { 'vDu', 'DiffViewOpenUnprocessedOwningSide' }, -- C-c v D u
  { 've', 'ViewNewEmpty' },              -- C-c v e
  { 'vh', 'HeraldsToggle' },             -- C-c v h
  { 'vl', 'RestrictRepoSet' },            -- C-c v l
  { 'vL', 'ToggleRepoOverlayOnLinks' }, -- C-c v L
  { 'vm', 'ViewMetadata' },              -- C-c v m
  { 'va', 'ViewAncestry' },           -- C-c v a
  { 'vp', 'CyclePerspective' },       -- C-c v p
  { 'vi', 'ReadableIdsToggle' },         -- C-c v i
  { 'vI', 'ReadableIdsRefresh' },        -- C-c v I
  { 'vs', 'ViewLinkstack' },               -- C-c v s
  { 'vu', 'ToggleFollowDedupOverlay' },      -- C-c v u
  { 'vw', 'ViewWithoutMetadata' },       -- C-c v w
  { 'hp', 'DescribeAtPoint' },           -- C-c h p
  { 'ic', 'IterateOverChildren' },       -- C-c i c
  { 'is', 'IterateOverSiblings' },       -- C-c i s
  { 'ni', 'NextId' },                    -- C-c n i
  { 'pi', 'PrevId' },                    -- C-c p i
  { 'u', 'PushId' },                     -- C-c u
  { 'U', 'PushAncestry' },               -- C-c U
  { 'oi', 'PasteId' },                   -- C-c o i
  { 'ol', 'PasteLink' },                 -- C-c o l
  { 'on', 'PasteNode' },                 -- C-c o n
  { 'Oi', 'PopId' },                     -- C-c O i
  { 'Ol', 'PopLink' },                   -- C-c O l
  { 'On', 'PopNode' },                   -- C-c O n
  { 'tu', 'InvestigateUnknownNode' },    -- C-c t u
  { 'z', 'ZippyMode' },                  -- C-c z
}

---The keys, under <localleader>, of the follow-confirmation buffer
---(skg.save.confirmations.show_follow_confirmation): Emacs's C-c C-c and C-c C-k there.
M.follow_confirmation_bindings = { approve = 'cc', decline = 'ck' }

---The subset used by .skg file buffers (the file-minor-mode analog).
---The seven keys of 'M.global_bindings' are here too, so that zippy,
---which reads this table and not the global one, reaches them.
M.file_bindings = {
  { 'ff', 'Search' }, { 'fi', 'SearchInteractive' },
  { 'fl', 'SearchMakeLink' }, { 'hd', 'Define' },
  { 'gi', 'GotoById' }, { 'gI', 'GotoByIdAsRoot' }, { 'vl', 'RestrictRepoSet' },
  { 'gg', 'GotoMostFocused' }, { 'GG', 'GotoMostFocusedAndCloseThis' },
  { 'gl', 'GotoLeastFocused' },
  { 'gr', 'GotoAsRoot' }, { 'Gr', 'GotoAsRootAndCloseThis' },
  { 'ni', 'NextId' }, { 'pi', 'PrevId' },
  { 'oi', 'PasteId' }, { 'ol', 'PasteLink' }, { 'on', 'PasteNode' },
  { 'Oi', 'PopId' }, { 'Ol', 'PopLink' }, { 'On', 'PopNode' },
  { 'z', 'ZippyMode' },
}

---The subset used by read-only report buffers: an unknown node's
---investigation and the import result.
M.report_bindings = {
  { 'ff', 'Search' }, { 'fi', 'SearchInteractive' }, { 'hd', 'Define' },
  { 'gg', 'GotoMostFocused' }, { '<C-o>', 'GotoMostFocused' },
  { 'GG', 'GotoMostFocusedAndCloseThis' },
  { 'gl', 'GotoLeastFocused' },
  { 'gr', 'GotoAsRoot' }, { 'Gr', 'GotoAsRootAndCloseThis' },
  { 'gi', 'GotoById' }, { 'gI', 'GotoByIdAsRoot' }, { 'Gi', 'GotoByIdAndCloseThis' },
  { 'gm', 'GotoInGit' }, { 'Gm', 'GotoInGitAndCloseThis' },
  { 'gM', 'GotoInGitParent' }, { 'GM', 'GotoInGitParentAndCloseThis' },
  { 've', 'ViewNewEmpty' }, { 'vl', 'RestrictRepoSet' },
  { 'vs', 'ViewLinkstack' },
  { 'ni', 'NextId' }, { 'pi', 'PrevId' },
  { 'u', 'PushId' }, { 'U', 'PushAncestry' },
  { 'oi', 'PasteId' }, { 'ol', 'PasteLink' }, { 'on', 'PasteNode' },
  { 'Oi', 'PopId' }, { 'Ol', 'PopLink' }, { 'On', 'PopNode' },
  { 'z', 'ZippyMode' },
}

---The subset used by terminal buffers, the analog of Emacs's shell-mode
---bindings: paste and pop an ID or a link, sent to the terminal's job.
M.terminal_bindings = {
  { 'oi', 'PasteId' }, { 'ol', 'PasteLink' },
  { 'Oi', 'PopId' }, { 'Ol', 'PopLink' },
}

---The keys of every buffer, bound globally by plugin/skg.lua, as
---Emacs binds them with 'global-set-key'.
M.global_bindings = {
  { 'ff', 'Search' },             -- C-c f RET
  { 'fi', 'SearchInteractive' },  -- C-c f i
  { 'fl', 'SearchMakeLink' },     -- C-c f l
  { 'hd', 'Define' },             -- C-c h d
  { 'gi', 'GotoById' },           -- C-c g i
  { 'gI', 'GotoByIdAsRoot' },     -- C-c g I
  { 'vl', 'RestrictRepoSet' },    -- C-c v l
}

---The keys of neogit's buffers (bound by plugin/skg.lua), as Emacs
---binds them in magit's. Neogit's buffers cannot be written to, so the
---linkstack keys are absent.
M.neogit_bindings = {
  { 'gg', 'GotoMostFocused' }, { 'GG', 'GotoMostFocusedAndCloseThis' },
  { 'gl', 'GotoLeastFocused' },
  { 'gr', 'GotoAsRoot' }, { 'Gr', 'GotoAsRootAndCloseThis' },
  { 'ni', 'NextId' }, { 'pi', 'PrevId' },
}

---The keys of netrw's and oil's directory listings (bound by
---plugin/skg.lua), as Emacs binds them in dired's: only the goto keys,
---since the linkstack keys need a title, which a listing's line lacks.
M.dired_bindings = {
  { 'gg', 'DiredGoto' }, { 'GG', 'DiredGotoAndCloseThis' },
  { 'gr', 'DiredGotoAsRoot' }, { 'Gr', 'DiredGotoAsRootAndCloseThis' },
}

---Apply M.global_bindings to every buffer, as global mappings.
function M.apply_global_bindings ()
  for _, binding in ipairs(M.global_bindings) do
    local name = binding[2]
    vim.keymap.set('n', '<localleader>' .. binding[1], function ()
      M.invoke(name)
    end, { desc = M.commands[name].desc })
  end
end

---Apply BINDINGS (localleader pairs) buffer-locally to BUF.
---@param buf integer
---@param bindings table[]
function M.apply_bindings (buf, bindings)
  for _, binding in ipairs(bindings) do
    local lhs, name = binding[1], binding[2]
    vim.keymap.set('n', '<localleader>' .. lhs, function ()
      M.invoke(name)
    end, { buffer = buf, desc = M.commands[name].desc })
  end
end

---Bind in BUF the keys of BINDINGS_NAME, the name of a table of
---keys here, and note it in 'vim.b.skg_bindings', which makes BUF an
---skg buffer, whose keys zippy reads (skg.zippy); give BUF zippy's
---keys if zippy is on.
---@param buf integer
---@param bindings_name string
function M.attach_bindings (buf, bindings_name)
  vim.b[buf].skg_bindings = bindings_name
  M.apply_bindings(buf, M[bindings_name])
  require('skg.zippy').update_buffer(buf)
end

---Attach the full content-view surface to BUF: the localleader
---bindings, the ]i/[i motions, and the '^' title toggle; and make
---nvim-orgmode's open-at-point run Goto there (M.wrap_org_open_at_point).
---@param buf integer
function M.attach_content_view (buf)
  M.attach_bindings(buf, 'content_view_bindings')
  M.wrap_org_open_at_point()
  vim.keymap.set('n', ']i', function () M.invoke('NextId') end,
                 { buffer = buf, desc = M.commands.NextId.desc })
  vim.keymap.set('n', '[i', function () M.invoke('PrevId') end,
                 { buffer = buf, desc = M.commands.PrevId.desc })
  vim.keymap.set('n', '^', function () M.invoke('BeginningOfLine') end,
                 { buffer = buf,
                   desc = M.commands.BeginningOfLine.desc })
  vim.keymap.set('n', '<Tab>', 'za',
                 { buffer = buf, desc = 'Toggle the fold at point' })
  vim.keymap.set('n', '<S-Tab>', function ()
    -- Global visibility toggle: all closed <-> all open.
    if vim.wo.foldlevel > 0 then
      vim.wo.foldlevel = 0
    else
      vim.wo.foldlevel = 99 end
  end, { buffer = buf, desc = 'Toggle global fold visibility' })
  vim.keymap.set('n', 'cit', function ()
    require('skg.metadata').todo_cycle(1)
  end, { buffer = buf,
         desc = 'Cycle TODO keyword (metadata-safe)' })
  vim.keymap.set('n', 'ciT', function ()
    require('skg.metadata').todo_cycle(-1)
  end, { buffer = buf,
         desc = 'Cycle TODO keyword backward (metadata-safe)' })
end

---Attach the .skg-file subset to BUF.
---@param buf integer
function M.attach_file_buffer (buf)
  vim.b[buf].skg_file_buffer = true -- for skg.mode_line
  M.attach_bindings(buf, 'file_bindings')
  vim.keymap.set('n', ']i', function () M.invoke('NextId') end,
                 { buffer = buf, desc = M.commands.NextId.desc })
  vim.keymap.set('n', '[i', function () M.invoke('PrevId') end,
                 { buffer = buf, desc = M.commands.PrevId.desc })
end

---Attach the report subset to BUF, and make nvim-orgmode's
---open-at-point run Goto there (M.wrap_org_open_at_point).
---@param buf integer
function M.attach_report (buf)
  vim.b[buf].skg_report_buffer = true -- for skg.mode_line
  M.attach_bindings(buf, 'report_bindings')
  M.wrap_org_open_at_point()
end

---Wrap nvim-orgmode's open-at-point (its 'org_open_at_point' key,
---'<leader>oo' by default), so that in a view or a report it runs Goto,
---as Emacs's C-c C-o there runs skg-goto-most-focused in place of org's
---open-at-point, which cannot follow skg links. The wrap is on the
---class, so it reaches every buffer; elsewhere nvim-orgmode's own runs.
---Idempotent; a no-op without nvim-orgmode.
function M.wrap_org_open_at_point ()
  local ok, org_mappings = pcall(require, 'orgmode.org.mappings')
  if not ok or org_mappings.skg_wraps_open_at_point then return end
  org_mappings.skg_wraps_open_at_point = true
  local original = org_mappings.open_at_point
  org_mappings.open_at_point = function (...)
    if not (vim.b.skg_content_view or vim.b.skg_report_buffer) then
      return original(...) end
    M.invoke('GotoMostFocused')
  end
end

return M
