# Test fixtures for the followed-and-followers folder drawn by default.

Two repos: 'home' (owned) and 'away' (foreign).

Structure:
  home/
    1         contains 11, 12, 13, 14
    11        contains 111, follows 11-sees
    111       (leaf)
    12        follows 12-sees
    13        (leaf, no followers)
    14        contains 141
    141       (leaf)

  away/
    11-sees   (followee of 11)
    12-sees   (followee of 12)
    invisible (not referenced)

Expected content view from node 1:
  * 1
  ** 11
  *** followed-and-followers folder    <-- because 11 follows something
  *** 111
  ** 12
  *** followed-and-followers folder    <-- because 12 follows something
  ** 13               <-- no followed-and-followers folder (it follows nothing)
  ** 14               <-- no followed-and-followers folder (it follows nothing)
  *** 141
