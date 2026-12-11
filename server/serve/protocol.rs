//! The names on the wire: 'RequestType', every request a client may
//! send, read from its '(request . "NAME")' field, and 'TcpToClient',
//! every message type the server answers with. The fields each carries
//! are in 'docs/api-and-formats.org' and in each handler.

/// See api-and-formats.org for details.
/// Enum of all request types the server recognizes.
/// The client format is a string in the s-exp
/// ((request . "single root content view") ...).
/// Emacs sends these strings; the server parses them here.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RequestType {
  SingleRootContentView,
  AncestryView,
  SaveBuffer,
  CloseView,
  TextSearch,
  VerifyConnection,
  Shutdown,
  GetFilePath,
  HeraldRules,
  DescribeHeralds,
  HeraldsOn,
  SetHeraldScheme,
  DrawMetadata,
  DrawEdited,
  HeraldSchemes,
  RebuildSessionLifetimeStores,
  RerenderAllViews,
  RerenderViews,
  SetPerspective,
  StripBodyWhitespace,
  TitlesByIds,
  LinkStatuses,
  RelRepoInfo,
  FlagState,
  ListSkgrepoSets,
  SkgrepoRestriction,
  SetSkgrepoRestriction,
  ExportToOrg,
  ImportMdAndOrg,
  DeleteReferencesToAbsentNode,
  DiffView,
  StageAndCommit,
  ExtendDiffView,
  TransformViewToDiffView,
  MarkReplySwaths,
  InvestigateUnknownNode,
  ServerWarnings,
  Repos,
  FollowEmpty,
  CompleteTitle,
  CreateTitledNode,
}

impl RequestType {
  pub fn from_client_string (
    s : &str,
  ) -> Result<RequestType, String> {
    match s {
      "single root content view" => Ok (RequestType::SingleRootContentView),
      "ancestry view"            => Ok (RequestType::AncestryView),
      "save buffer"              => Ok (RequestType::SaveBuffer),
      "close view"               => Ok (RequestType::CloseView),
      "text search"              => Ok (RequestType::TextSearch),
      "verify connection"        => Ok (RequestType::VerifyConnection),
      "shutdown"                 => Ok (RequestType::Shutdown),
      "get file path"            => Ok (RequestType::GetFilePath),
      "herald rules"             => Ok (RequestType::HeraldRules),
      "describe heralds"         => Ok (RequestType::DescribeHeralds),
      "heralds on"               => Ok (RequestType::HeraldsOn),
      "set herald scheme"        => Ok (RequestType::SetHeraldScheme),
      "draw metadata"            => Ok (RequestType::DrawMetadata),
      "draw edited"              => Ok (RequestType::DrawEdited),
      "herald schemes"           => Ok (RequestType::HeraldSchemes),
      "rebuild session-lifetime stores"              => Ok (RequestType::RebuildSessionLifetimeStores),
      "rerender all views"       => Ok (RequestType::RerenderAllViews),
      "rerender views"           => Ok (RequestType::RerenderViews),
      "set perspective"   => Ok (RequestType::SetPerspective),
      "strip body whitespace"    => Ok (RequestType::StripBodyWhitespace),
      "titles by ids"            => Ok (RequestType::TitlesByIds),
      "link statuses"            => Ok (RequestType::LinkStatuses),
      "relRepo info"          => Ok (RequestType::RelRepoInfo),
      "flag state"            => Ok (RequestType::FlagState),
      "list repo sets"         => Ok (RequestType::ListSkgrepoSets),
      "skgrepo restriction"    => Ok (RequestType::SkgrepoRestriction),
      "set skgrepo restriction" => Ok (RequestType::SetSkgrepoRestriction),
      "export to org"            => Ok (RequestType::ExportToOrg),
      "import md and org"         => Ok (RequestType::ImportMdAndOrg),
      "delete references to absent node" => Ok (RequestType::DeleteReferencesToAbsentNode),
      "diff view"                => Ok (RequestType::DiffView),
      "stage and commit"         => Ok (RequestType::StageAndCommit),
      "extend diff view"         => Ok (RequestType::ExtendDiffView),
      "transform view to diff view" => Ok (RequestType::TransformViewToDiffView),
      "mark reply swaths processed" => Ok (RequestType::MarkReplySwaths),
      "investigate unknown node" => Ok (RequestType::InvestigateUnknownNode),
      "server warnings"          => Ok (RequestType::ServerWarnings),
      "repos"                    => Ok (RequestType::Repos),
      "follow-empty"               => Ok (RequestType::FollowEmpty),
      "complete title"             => Ok (RequestType::CompleteTitle),
      "create titled node"         => Ok (RequestType::CreateTitledNode),
      other => Err (format! ("Unsupported request type: {}", other)), }} }

/// IN DETAIL: See docs/api-and-formats.org
///
/// IN BRIEF: Enum of all message types the server sends to the client.
/// The client format is a string in the s-exp
/// (("response-type" "save-result") ...).
/// Emacs dispatches on these strings.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TcpToClient {
  ContentView,
  SaveLock, // Sent before the expensive save pipeline. Acknowledges the clients' broad lock of all local views; its server-known view ID list does not authorize narrowing.
  SaveRelaxLock, // Sent after preparation and the dirty-view conflict check, before mutation. Lists collateral targets plus every dirty conflict-check input. The client also retains the saved view, and may unlock unrelated clean views.
  SaveResult,
  SavePreview, // Terminal message of a save sent with (preview . "true"): what the save would hide and stop hiding, '(hides ("..." ...))', with its errors and warnings. Sent after SaveLock, in place of every other terminal message; nothing is written and no view is registered or rerendered.
  FollowConfirmation, // Terminal message of a save that found follow candidates and was not pre-approved: a write-protected buffer listing the foreign nodes about to be followed, for the user to approve (re-issue the save with (approved-follows . "true")) or decline. Sent after SaveLock, in place of SaveResult; nothing is committed.
  StrandedsConfirmation, // Terminal message of a save whose home skgrepo moves would strand relationships at their old, more private skgrepos, when the request carried no review of them. Lists each one; the client re-saves with (strandeds-reviewed . "true") and the chosen (reset-strandeds (RELATION RECORDER MEMBER) ...). Nothing is committed.
  DeleteFromConfirmation, // Terminal message of a save under a skgrepo restriction whose deletes would strip records the skgrepo restriction keeps out, when the request carried no (delete-from ...). Carries their count and a prompt; the client re-saves with (delete-from . "visible") or (delete-from . "all"). Nothing is committed.
  TelescopeHoistConfirmation, // Terminal message of a save whose current disk inputs select title/body below home. Carries only pid/home pairs and a publication warning; an approved retry carries the exact pids. Nothing is committed.
  OverPrivateTextTelescopeConfirmation, // A textual response would expose title/body selected below home under a skgrepo restriction. Carries only the operation, affected pids, and a prompt; the client may retry with an explicit per-pid approval. A save's (operation save-rerender) also names the views whose rerender it withheld, which the client releases by a "rerender views" request carrying the approval.
  CollateralView, // One streamed collateral-view update during save. Sent per-view between SaveLock and SaveResult.
  CloseView,
  SearchResults, // The search buffer: the hits, each with what the enrichment draws under it. Or a message to the user, when there are no hits or the search failed.
  GetFilePath,
  HeraldRules,
  DescribeHeralds, // The sentences describing one headline's heralds, '(lines "..." ...)', or '(error "...")'.
  ViewHeralds, // Unprompted: a view's heralds that changed, '(view "ID") (scheme "NAME") (complete t|nil) (heralds ("VNID" HERALD)...)', or '(view "ID") (scheme "NAME") (error "...")' ('server/serve/view_heralds.rs').
  HeraldsOn, // Whether the server now sends the connection its views' heralds, '(on t|nil)'.
  HeraldSchemeSet, // The scheme a view is drawn with now, '(view "ID") (scheme "NAME")'.
  DrawnMetadata, // The heralds of metadata drawn as headlines of no view, '(heralds HERALD...)', or '(error "...")'.
  HeraldSchemes, // The herald script's schemes, '(schemes "NAME"...)', or '(error "...")'.
  VerifyConnection,
  Shutdown,
  RebuildSessionLifetimeStores,
  RerenderLock,
  RerenderView,
  RerenderDone,
  StripBodyWhitespace,
  TitlesByIds,
  LinkStatuses,
  RelRepoInfo,
  FlagState,
  SkgrepoSets,
  SkgrepoRestriction,
  Perspective, // The answer to "set perspective": the view and its perspective, or a refusal in '(content ...)'. A rerender stream follows.
  ExportToOrg,
  ImportMdAndOrgHostMappingNeeded,
  ImportMdAndOrgPreview,
  ImportMdAndOrgResult,
  DeleteReferencesConfirmation,
  DeleteReferencesResult,
  DiffView, // One buffer of the diff view, or '(empty . t)' when that buffer would show nothing.
  StageAndCommit, // The per-skgrepo git-commits, or the processed summary with '(needs-confirmation . t)'. A rerender stream follows.
  ExtendDiffView, // The processed summary of the buffer of the diff view rerendered with every change editable, or a refusal. A rerender stream follows.
  TransformViewToDiffView, // The processed summary of the view rerendered as a buffer of the diff view, or a refusal. A rerender stream follows.
  MarkReplySwaths, // How many replies, swath nodes and newly marked leaves, with the processed summary, or a refusal. A rerender stream follows.
  InvestigateUnknownNode, // What git history says an unknown node used to be, or the node an ID resolves to, as Org text.
  Repos, // The configured skgrepos in privacy order, and the connection's skgrepo restriction.
  ServerWarnings, // What the server warned about as it started, '(warnings ("..." ...))'. Each client asks once per connection.
  FollowEmpty, // The answer to "follow-empty": what the empty follower writes (or, for a preview, would write), '(lines (...))' with the follower's ID, or '(refusal ...)' with the skgrepos to choose among and the one suggested. A rerender stream follows, empty for a preview or a refusal.
  CompleteTitle, // The answer to "complete title": the completed text, the IDs of the nodes it is the title of, and the titles offered ('title_completion.rs').
  CreateTitledNode, // The answer to "create titled node": '(node-id ID)', or '(refusal ...)' with the skgrepos to choose among and the one suggested.
  RepoFilesReloaded, // Unprompted, between requests: what the repo watcher reloaded, '(reloaded ((SKGREPO N) ...)) (warnings ("..." ...)) (view-ids (ID ...))', the views naming the connection's open views that show a changed node.
  Error,
}

impl TcpToClient {
  pub fn repr_in_client (
    &self,
  ) -> &'static str {
    match self {
      TcpToClient::ContentView      => "content-view",
      TcpToClient::SaveLock         => "save-lock",
      TcpToClient::SaveRelaxLock    => "save-relax-lock",
      TcpToClient::SaveResult       => "save-result",
      TcpToClient::SavePreview      => "save-preview",
      TcpToClient::FollowConfirmation => "follow-confirmation",
      TcpToClient::StrandedsConfirmation =>
        "strandeds-confirmation",
      TcpToClient::DeleteFromConfirmation =>
        "delete-from-confirmation",
      TcpToClient::TelescopeHoistConfirmation =>
        "telescope-hoist-confirmation",
      TcpToClient::OverPrivateTextTelescopeConfirmation =>
        "overPrivateText-telescope-confirmation",
      TcpToClient::CollateralView   => "collateral-view",
      TcpToClient::CloseView        => "close-view",
      TcpToClient::SearchResults    => "search-results",
      TcpToClient::GetFilePath      => "get-file-path",
      TcpToClient::HeraldRules      => "herald-rules",
      TcpToClient::DescribeHeralds  => "describe-heralds",
      TcpToClient::ViewHeralds      => "view-heralds",
      TcpToClient::HeraldsOn        => "heralds-on",
      TcpToClient::HeraldSchemeSet  => "herald-scheme-set",
      TcpToClient::DrawnMetadata    => "drawn-metadata",
      TcpToClient::HeraldSchemes    => "herald-schemes",
      TcpToClient::VerifyConnection => "verify-connection",
      TcpToClient::Shutdown         => "shutdown",
      TcpToClient::RebuildSessionLifetimeStores       => "rebuild-session-lifetime-stores",
      TcpToClient::RerenderLock     => "rerender-lock",
      TcpToClient::RerenderView     => "rerender-view",
      TcpToClient::RerenderDone     => "rerender-done",
      TcpToClient::StripBodyWhitespace => "strip-body-whitespace",
      TcpToClient::TitlesByIds      => "titles-by-ids",
      TcpToClient::LinkStatuses     => "link-statuses",
      TcpToClient::RelRepoInfo    => "relRepo-info",
      TcpToClient::FlagState     => "flag-state",
      TcpToClient::SkgrepoSets       => "repo-sets",
      TcpToClient::SkgrepoRestriction => "skgrepo-restriction",
      TcpToClient::Perspective => "perspective",
      TcpToClient::ExportToOrg      => "export-to-org",
      TcpToClient::ImportMdAndOrgHostMappingNeeded => "import-md-and-org-host-mapping-needed",
      TcpToClient::ImportMdAndOrgPreview => "import-md-and-org-preview",
      TcpToClient::ImportMdAndOrgResult => "import-md-and-org-result",
      TcpToClient::DeleteReferencesConfirmation => "delete-references-confirmation",
      TcpToClient::DeleteReferencesResult => "delete-references-result",
      TcpToClient::DiffView         => "diff-view",
      TcpToClient::StageAndCommit   => "stage-and-commit",
      TcpToClient::ExtendDiffView => "extend-diff-view",
      TcpToClient::TransformViewToDiffView => "transform-view-to-diff-view",
      TcpToClient::MarkReplySwaths => "mark-reply-swaths",
      TcpToClient::InvestigateUnknownNode => "investigate-unknown-node",
      TcpToClient::ServerWarnings   => "server-warnings",
      TcpToClient::Repos            => "repos",
      TcpToClient::FollowEmpty        => "follow-empty",
      TcpToClient::CompleteTitle      => "complete-title",
      TcpToClient::CreateTitledNode   => "create-titled-node",
      TcpToClient::RepoFilesReloaded => "repo-files-reloaded",
      TcpToClient::Error            => "error", }} }
