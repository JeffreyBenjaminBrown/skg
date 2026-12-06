//! This file defines the membership predicates of save-instruction
//! extraction.
//! .
//! These small functions encode hard-won policy about which buffer
//! positions count as members of the folder their parent
//! represents.
//! .
//! None of them dedups: duplicate content members are a validation
//! error ('claiming_children_have_distinct_gnids'), and duplicate
//! defining-folder members are silently deduplicated at emission.

use crate::types::viewnode::{NodeEditRequest, Occurrence};

/// This returns true iff the given occurrence counts as a
/// member of the writable partner folder (a followsFolder) that is
/// its parent. To count, it must be a member
/// and not marked for deletion.
pub fn member_counts_for_partnerFolder (
  t : &Occurrence,
) -> bool {
  t . claimsMembership
    && !matches!( t . edit_request (),
                  Some (&NodeEditRequest::Delete)) }

/// This returns true iff the given occurrence counts as content
/// of its parent. The condition coincides with
/// 'member_counts_for_partnerFolder', but the two policies are
/// conceptually distinct, so each keeps its own name.
/// (The caller must also know the child is in content position;
/// that is context, not a fact about the node.)
pub fn occurrence_child_counts_as_content (
  t : &Occurrence,
) -> bool {
  member_counts_for_partnerFolder (t) }

/// This returns true iff the given occurrence, marked for deletion,
/// is a mirror carrying '(inPlaceOf N)', which, under a parent
/// the user does not own, still stands in that parent's list for N
/// ('content_members' in 'traverse.rs' asks only there). Deleting it
/// deletes the mirror, which the list never named; the list keeps N,
/// so a follower deleted where it stands in place of another's original
/// leaves that original's parent as its author wrote it, unfollowed, and
/// N is drawn again there. Under a parent the user owns, the deletion
/// still takes N out of the list too, as it did before 2026-11-15
/// (and so, in a follower, hides N). Removing the headline removes N
/// from any list, as removing any child does ('docs/follows.org',
/// "Taking back a follower").
pub fn deleted_mirror_keeps_its_original (
  t : &Occurrence,
) -> bool {
  t . claimsMembership
    && t . in_place_of . is_some ()
    && matches!( t . edit_request (),
                 Some (&NodeEditRequest::Delete)) }

/// This returns true iff the given occurrence, a child of a
/// editable followee-as-such, counts as visible content of the
/// followee. That visible content is the signal from which the
/// follower's hides/unhides are inferred.
pub fn occurrence_child_counts_as_visible_content (
  t : &Occurrence,
) -> bool {
  t . claimsMembership
    && !matches!( t . edit_request (),
                  Some (&NodeEditRequest::Delete)) }

/// This returns true iff the save reads the children of the editable
/// occurrence 't', standing anywhere but as a member as such of a
/// followed-and-followers folder, as its whole content. Not when its line says that
/// the view drew it showing its content only in part
/// ('Occurrence::shows_content_in_part'), as a member as such: it was
/// moved from there, so the view never drew the rest of its content.
/// The save then leaves its content as the graph has it, reading what
/// stands under it as no list, and the next view draws that content
/// whole ('docs/follows.org', "Moving a member out of the folder").
pub fn children_are_its_whole_content (
  t : &Occurrence,
) -> bool {
  ! t . shows_content_in_part }
