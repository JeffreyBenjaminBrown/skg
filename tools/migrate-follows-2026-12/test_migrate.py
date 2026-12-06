import os, sys, tempfile, unittest
sys . path . insert (0, os . path . dirname (os . path . abspath (__file__)))
from migrate import migrated, main

class Migrate (unittest . TestCase):
  def test_an_echoing_follower (self):
    self . assertEqual (
      migrated ("follows:\n- title\n- body\npid: f\nforks:\n- n\n"),
      "echoes:\n- title\n- body\npid: f\nfollows:\n- n\n")
  def test_a_follower_alone (self):
    self . assertEqual ( migrated ("title: t\npid: x\nforks:\n- n\nhides:\n- h\n"),
                         "title: t\npid: x\nfollows:\n- n\nhides:\n- h\n")
  def test_a_body_line_is_never_a_key (self):
    text = "title: t\npid: x\nbody: |2-\n  forks: not a key\n  follows: neither\nforks:\n- n\n"
    self . assertEqual ( migrated (text),
      "title: t\npid: x\nbody: |2-\n  forks: not a key\n  follows: neither\nfollows:\n- n\n")
  def test_new_and_untouched_files_need_nothing (self):
    self . assertIsNone ( migrated ("title: t\npid: x\nfollows:\n- n\n") )
    self . assertIsNone ( migrated ("title: t\npid: x\n") )
  def test_a_section_that_echoes_without_forks (self):
    self . assertEqual ( migrated ("pid: x\nfollows:\n- title\n"), "pid: x\nechoes:\n- title\n" )
  def test_a_mixed_file_is_refused (self):
    with self . assertRaises (ValueError):
      migrated ("pid: x\nforks:\n- n\nfollows:\n- n\n")
    with self . assertRaises (ValueError):
      migrated ("echoes:\n- title\npid: x\nforks:\n- n\n")
  def test_main_rewrites_files_in_place (self):
    with tempfile . TemporaryDirectory () as d:
      p = os . path . join (d, 'a.skg')
      open (p, 'w') . write ("pid: a\nforks:\n- n\n")
      self . assertEqual ( main ([ d ]), 0 )
      self . assertEqual ( open (p) . read (), "pid: a\nfollows:\n- n\n" )

if __name__ == '__main__':
  unittest . main ()
