use skg::test_utils::load_config_with_overrides;
use skg::test_utils::single_root_view_text;
use skg::types::config::SkgConfig;
use skg::types::misc::ID;
use std::error::Error;

#[test]
fn one_followee_has_contextual_counts_under_two_followers (
) -> Result<(), Box<dyn Error>> {
  let config : SkgConfig = load_config_with_overrides (
    "tests/followee_heralds/fixtures/skgconfig.toml",
    Some ("skg-test-followee-heralds"), &[] ) ?;
  for (follower, numerator) in [("A1", 1), ("A2", 2)] {
    let view : String = single_root_view_text (
      &config, None, &ID::from (follower) ) ?;
    let b_line : &str = view . lines ()
      . find (|line| line . contains ("(gnid B)"))
      . expect ("shared followee in view");
    assert! (b_line . contains (&format! (
      "(contains (out 3 (unintegrated {}))", numerator)),
      "{} must report its own U over B's graph-level D: {}",
      follower, view);
  }
  Ok (( )) }
