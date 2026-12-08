// cargo nextest run -E 'test(herald_tokens::)'
//
// The server now emits semantic relationship facts; presentation lives
// in the clients. These pin the wire the emitter produces: the forms
// '(rels ...)', '(props ...)' and '(birth ...)', joined here by a space.

use skg::dbs::in_rust_graph::relation_accessors::NodeRelation;
use skg::herald_tokens::{
  relationship_heralds_sexp, AncestorFlags, BirthFact, ForeignMembers,
  RelationshipHeralds, Side};
use skg::types::viewnode::RelationCounts;

fn counts () -> RelationCounts { RelationCounts::default () }

fn emit (
  c     : &RelationCounts,
  al    : usize,
  ex    : usize,
  f     : &AncestorFlags,
  birth : &[BirthFact],
) -> Option<String> {
  joined ( relationship_heralds_sexp (c, al, ex, 0, f, birth, None, &ForeignMembers::default ()) ) }

/// The forms that have something to say, joined by a space; None when
/// none has.
fn joined (
  heralds : RelationshipHeralds,
) -> Option<String> {
  let forms : Vec<&String> = heralds . forms () . collect ();
  ( ! forms . is_empty () ) . then ( || forms . iter ()
    . map ( |form| form . as_str () ) . collect::<Vec<&str>> () . join (" ") ) }

#[test]
fn contains_birth () {
  // aC: its parent contains it (1 container, gen 1), born of contains.
  let c = RelationCounts { containers : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Contains, true, 1);
  assert_eq! (
    emit (&c, 0, 0, &f,
          &[BirthFact::new (NodeRelation::Contains, Side::In, Some (1))])
      . as_deref (),
    Some ("(rels (contains (in 1 (ancestors 1)))) (birth (contains in 1))") );
}

#[test]
fn contains_both_sides_and_multi () {
  // 2aC1: 2 containers (one the parent), contains 1, born of contains.
  let c = RelationCounts { containers : 2, contents : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Contains, true, 1);
  assert_eq! (
    emit (&c, 0, 0, &f,
          &[BirthFact::new (NodeRelation::Contains, Side::In, Some (1))])
      . as_deref (),
    Some ("(rels (contains (in 2 (ancestors 1)) (out 1))) (birth (contains in 1))") );
}

#[test]
fn contains_multi_not_birth () {
  // 3C: 3 containers, none tracked, not a birth. Just the count fact.
  let c = RelationCounts { containers : 3, .. counts () };
  assert_eq! (
    emit (&c, 0, 0, &AncestorFlags::default (), &[]) . as_deref (),
    Some ("(rels (contains (in 3)))") );
}

#[test]
fn followee_as_such () {
  // bK: grandparent (gen 2) follows it, born of followers.
  let c = RelationCounts { followers : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Follows, true, 2);
  assert_eq! (
    emit (&c, 0, 0, &f,
          &[BirthFact::new (NodeRelation::Follows, Side::In, Some (2))])
      . as_deref (),
    Some ("(rels (follows (in 1 (ancestors 2)))) (birth (follows in 2))") );
}

#[test]
fn contextual_content_distinguishes_applicable_zero_from_absent () {
  let c = RelationCounts { containers : 2, contents : 8, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Contains, false, 2);
  f . contents_unintegrated_out . push (2);
  let normal = emit (&c, 0, 0, &f, &[]) . unwrap ();
  assert_eq! (normal, "(rels (contains (in 2) (out 8 (ancestors 2))))");
  let contextual = joined ( relationship_heralds_sexp (
    &c, 0, 0, 0, &f, &[], Some (2), &ForeignMembers::default ()) ) . unwrap ();
  assert_eq! (contextual,
    "(rels (contains (in 2) (out 8 (ancestors 2) (unintegrated 2 (ancestors 2)))))");
  let zero = joined ( relationship_heralds_sexp (
    &c, 0, 0, 0, &AncestorFlags::default (), &[], Some (0),
    &ForeignMembers::default ()) ) . unwrap ();
  assert_eq! (zero, "(rels (contains (in 2) (out 8 (unintegrated 0))))");
}

#[test]
fn foreign_members_are_a_subset_of_the_in_sides_of_contains_and_hides () {
  // a/2C3 1/H: the parent, foreign, and a note of the user's contain
  // it, and a foreign note hides it. Follows and mentions never say so,
  // nor does an out-side; none foreign says nothing.
  let c = RelationCounts { containers : 2, contents : 1, hiders : 1,
                           hides : 1, followers : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Contains, true, 1);
  f . containers_foreign_in . push (1);
  let both = ForeignMembers { containers : 1, hiders : 1 };
  assert_eq! (
    joined ( relationship_heralds_sexp (
      &c, 0, 0, 0, &f, &[], None, &both) ) . as_deref (),
    Some ("(rels (contains (in 2 (ancestors 1) (foreign 1 (ancestors 1))) (out 1)) \
           (follows (in 1)) (hides (in 1 (foreign 1)) (out 1)))") );
  let hiders_only = ForeignMembers { hiders : 1, .. ForeignMembers::default () };
  f . containers_foreign_in . clear ();
  assert_eq! (
    joined ( relationship_heralds_sexp (
      &c, 0, 0, 0, &f, &[], None, &hiders_only) ) . as_deref (),
    Some ("(rels (contains (in 2 (ancestors 1)) (out 1)) \
           (follows (in 1)) (hides (in 1 (foreign 1)) (out 1)))") );
}

#[test]
fn follower_of_its_grandparent_out_side () {
  // Kb: it follows its grandparent (out, gen 2), born of followers.
  let c = RelationCounts { followees : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Follows, false, 2);
  assert_eq! (
    emit (&c, 0, 0, &f,
          &[BirthFact::new (NodeRelation::Follows, Side::Out, Some (2))])
      . as_deref (),
    Some ("(rels (follows (out 1 (ancestors 2)))) (birth (follows out 2))") );
}

#[test]
fn compound_partner_folders_two_births_in_fixed_order () {
  // HiddenInFollowPartner: born of both hides (gen 4) and contains (gen 2).
  // Relations emitted contains-first; birth lists in the given order.
  let c = RelationCounts { hiders : 1, containers : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Hides, true, 4);
  f . record (NodeRelation::Contains, true, 2);
  assert_eq! (
    emit (&c, 0, 0, &f,
          &[BirthFact::new (
              NodeRelation::Hides, Side::In, Some (4)),
            BirthFact::new (NodeRelation::Contains, Side::In, Some (2))])
      . as_deref (),
    Some ("(rels (contains (in 1 (ancestors 2))) \
           (hides (in 1 (ancestors 4)))) \
           (birth (hides in 4) (contains in 2))") );
}

#[test]
fn link_counts_and_interesting_subset () {
  let mk = | total, substantive, targets | {
    let cc = RelationCounts {
      link_total : total, link_substantive : substantive,
      link_targets : targets,
      .. counts () };
    emit (&cc, 0, 0, &AncestorFlags::default (), &[]) };
  assert_eq! ( mk (3, 1, 2) . as_deref (),
    Some ("(rels (mentions (in 3 (substantive 1)) (out 2)))") );
  assert_eq! ( mk (3, 0, 0) . as_deref (),
    Some ("(rels (mentions (in 3 (substantive 0))))") );
  assert_eq! ( mk (0, 0, 2) . as_deref (),
    Some ("(rels (mentions (out 2)))") );
  assert_eq! ( mk (0, 0, 0), None );
}

#[test]
fn mentioner_birth_out_only () {
  // La: it links to its parent (out, gen 1), born of links.
  let c = RelationCounts { link_targets : 1, .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Mentions, false, 1);
  assert_eq! (
    emit (&c, 0, 0, &f,
          &[BirthFact::new (NodeRelation::Mentions, Side::Out, Some (1))])
      . as_deref (),
    Some ("(rels (mentions (out 1 (ancestors 1)))) (birth (mentions out 1))") );
}

#[test]
fn link_ancestor_membership_includes_interesting_subset () {
  let c = RelationCounts {
    link_total : 2, link_substantive : 1, link_targets : 3,
    .. counts () };
  let mut f = AncestorFlags::default ();
  f . record (NodeRelation::Mentions, true, 1);
  f . mentions_substantive_in . push (1);
  f . record (NodeRelation::Mentions, false, 2);
  assert_eq! (
    emit (&c, 0, 0, &f, &[]) . as_deref (),
    Some ("(rels (mentions (in 2 (ancestors 1) (substantive 1 (ancestors 1))) (out 3 (ancestors 2))))") );
}

#[test]
fn aliases_and_extra_ids () {
  // A root: contains 5, is contained by 2, 3 aliases, 1 extra id.
  let c = RelationCounts { containers : 2, contents : 5, .. counts () };
  assert_eq! (
    emit (&c, 3, 1, &AncestorFlags::default (), &[]) . as_deref (),
    Some ("(rels (contains (in 2) (out 5))) (props (aliases 3) (extraIds 1))") );
}

#[test]
fn true_flags_are_counted_and_zero_is_omitted () {
  assert_eq! (
    joined ( relationship_heralds_sexp (
      &counts (), 0, 0, 2, &AncestorFlags::default (), &[], None,
      &ForeignMembers::default ()) )
      . as_deref (),
    Some ("(props (flags 2))") );
  assert_eq! (emit (&counts (), 0, 0, &AncestorFlags::default (), &[]),
              None); }

#[test]
fn nothing_to_say_is_none () {
  assert_eq! ( emit (&counts (), 0, 0, &AncestorFlags::default (), &[]),
               None );
}
