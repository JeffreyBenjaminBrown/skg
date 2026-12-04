"""The digest 'view ID --since TIME' writes beside a view's files,
'NAME.since.org': the nodes of the view whose '.skg' files changed on
disk after TIME, each under its view-ancestors, which are shown by
title alone. It is for reading: no command reads it back. It answers
"what was added or edited here since I last looked", which the
compact view answers only to one who reads all of it.

A node's file is 'ID.skg' in its skgrepo's folder, which the server's
'repos' response names; a path it gives relative to its data root (the
folder of its config) is read against '--data-root'."""

import datetime
import os
import re

from sexp import metadata_form, sexp_to_text
from server_connection import (
  SkgToolError, request_line, require_response_type, response_field )
from full_view import headline_gnid, headline_kind, headline_node_repo
from compact_view import root_containers_folders

SINCE_SUFFIX = ".since.org"

# What ends the headline of a changed node, before the time its file
# was modified.
CHANGED_MARK = "◆"

AGE_PATTERN = re . compile ( r'^(\d+)([mhd])$' )
SECONDS_OF_AGE_UNIT = { "m" : 60, "h" : 3600, "d" : 86400 }

def since_time_of_text (text, now = None):
  """The time TEXT names, in seconds since the epoch: an age before
  NOW ('90m', '36h', '2d'), or an ISO date or date and time, read as
  UTC unless it ends in an offset or 'Z'."""
  age = AGE_PATTERN . match (text)
  if age:
    if now is None:
      now = datetime . datetime . now ( datetime . timezone . utc ) . timestamp ()
    return now - int ( age . group (1) ) * SECONDS_OF_AGE_UNIT [ age . group (2) ]
  try:
    time = datetime . datetime . fromisoformat (
      text [ : -1 ] + "+00:00" if text . endswith ("Z") else text )
  except ValueError:
    raise SkgToolError (
      f"'--since {text}' names no time. Give a date ('2026-12-03'), a "
      "date and time ('2026-12-03T14:05', UTC unless it ends in an offset "
      "or 'Z'), or an age ('90m', '36h', '2d')." )
  if time . tzinfo is None:
    time = time . replace ( tzinfo = datetime . timezone . utc )
  return time . timestamp ()

def time_text (seconds):
  return datetime . datetime . fromtimestamp (
    seconds, datetime . timezone . utc ) . strftime ("%Y-%m-%d %H:%MZ")

def repo_paths_of_server (connection, data_root):
  """{SKGREPO: its folder's absolute path}, for every skgrepo of the
  server's config. The server gives a path below its data root relative
  to it; DATA_ROOT names that folder. Without one, such a path is
  refused, naming the skgrepos."""
  response = connection . request ( request_line ("repos") )
  require_response_type (response, "repos")
  paths = {}
  relative = []
  for entry in response_field (response, "repos") or []:
    entry = [ None ] + entry
    name = sexp_to_text ( metadata_form (entry, "name") [1] )
    path = sexp_to_text ( metadata_form (entry, "path") [1] )
    if not os . path . isabs (path):
      relative . append (name)
      if data_root is not None:
        path = os . path . join ( os . path . abspath (data_root), path )
    paths [name] = path
  if relative and data_root is None:
    raise SkgToolError (
      "'--since' reads the times of the notes' files, and the server gives "
      "the folders of these skgrepos relative to its data root: "
      + ", " . join (relative) + ". Name that folder (the one holding the "
      "server's config) with '--data-root DIR' or SKG_DATA_ROOT." )
  return paths

def modified_time_of_node (metadata, repo_paths):
  """When the file of the node a headline's METADATA names was last
  modified, in seconds since the epoch; None when it names no node, or
  no file is found for it."""
  if metadata is None or headline_kind (metadata) != "node":
    return None
  node_id = headline_gnid (metadata)
  repo_path = repo_paths . get ( headline_node_repo (metadata) )
  if node_id is None or repo_path is None:
    return None
  try:
    return os . path . getmtime (
      os . path . join ( repo_path, node_id + ".skg" ))
  except OSError:
    return None

def since_digest_lines (since_text, since_time, repo_paths,
                        lines_by_view_line, compact_file_name):
  """The digest's lines. LINES_BY_VIEW_LINE is [(VIEWLINE, its compact
  line)] for every line of the view. A node whose file was modified
  after SINCE_TIME is shown with its body, its headline ending in
  'CHANGED_MARK' and that time; above it stands each of its
  view-ancestors, once, by its headline alone. The roots' containers
  folders are left out: what stands there is around the view's nodes,
  not among them."""
  in_containers_folder = {
    line_number
    for _anchor, line_numbers in root_containers_folders (
      [ view_line for view_line, _text in lines_by_view_line ] )
    for line_number in line_numbers }
  tree = []
  # The headlines above the current line: [level, compact line, shown].
  ancestors = []
  node_count = changed_count = fileless_count = 0
  showing_body = False
  for view_line, text in lines_by_view_line:
    if view_line . line_number in in_containers_folder:
      continue
    if not view_line . is_headline:
      if showing_body:
        tree . append (text)
      continue
    level = len ( view_line . stars )
    while ancestors and ancestors [-1] [0] >= level:
      ancestors . pop ()
    modified = modified_time_of_node ( view_line . metadata, repo_paths )
    is_node = ( view_line . metadata is not None
                and headline_kind ( view_line . metadata ) == "node"
                and headline_gnid ( view_line . metadata ) is not None )
    if is_node:
      node_count += 1
      if modified is None:
        fileless_count += 1
    showing_body = modified is not None and modified > since_time
    if showing_body:
      changed_count += 1
      for ancestor in ancestors:
        if not ancestor [2]:
          tree . append ( ancestor [1] )
          ancestor [2] = True
      tree . append ( f"{text} {CHANGED_MARK} { time_text (modified) }" )
    ancestors . append ( [ level, text, showing_body ] )
  header = [
    f"# For reading only: what changed in {compact_file_name} since "
    f"{ time_text (since_time) } ('--since {since_text}').",
    f"# A headline ending in '{CHANGED_MARK} TIME' is a node whose file "
    "was modified then; its body follows it.",
    "# Every other headline is one of its ancestors in the view, shown "
    "by its title alone.",
    f"# Nodes in the view { node_count } (the containers folders not "
    f"counted), changed { changed_count }"
    + ( f", with no file found { fileless_count }" if fileless_count else "" )
    + "." ]
  return header + tree

def write_since_digest (out_dir, base_name, since_text, since_time,
                        repo_paths, lines_by_view_line):
  """Write the digest beside the view's files; return its path."""
  path = os . path . join ( out_dir, base_name + SINCE_SUFFIX )
  with open (path, "w", encoding = "utf-8") as output_file:
    output_file . write ( "\n" . join ( since_digest_lines (
      since_text, since_time, repo_paths, lines_by_view_line,
      base_name + ".compact.org" )) + "\n" )
  return path
