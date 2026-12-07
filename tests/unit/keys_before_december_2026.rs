use super::*;

#[test]
fn only_whole_top_level_key_lines_are_renamed () {
  assert_eq! (
    renamed_key_lines (
      "follows:\n- title\npid: f\nbody: |2-\n  follows: in the body\nforks:\n- n\nfollowsX: 1\n",
      &READ_AS ),
    "echoes:\n- title\npid: f\nbody: |2-\n  follows: in the body\nfollows:\n- n\nfollowsX: 1\n" ); }

#[test]
fn a_file_without_the_keys_is_returned_as_it_is () {
  let text : &str = "title: a\npid: a\ncontains:\n- b\n";
  assert! ( matches! ( renamed_key_lines (text, &READ_AS), Cow::Borrowed (_) )); }

#[test]
fn off_by_default_nothing_is_renamed () {
  assert! ( ! on () );
  assert_eq! ( read ("forks:\n- n\n"), "forks:\n- n\n" );
  assert_eq! ( written_key ("follows"), "follows" ); }
