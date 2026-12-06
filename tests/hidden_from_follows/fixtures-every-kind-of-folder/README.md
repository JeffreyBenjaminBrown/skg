# Every Kind of Folder

Tests that both `HiddenOutsideOfFollowPartnersFolder` and `HiddenInFollowPartnerFolder` collectors appear when needed.

## PITFALL: id "E" <=> title "followee-"

Most nodes have titles equal to their IDs.
Followees don't, though.
The test function 'add_editable_view_request_to_followees'
needs an easy way to find them,
so in their titles (which used to match)
I have replaced "E" with "followee-".

## Graph Structure

```
R (follower)
├── contains: [R1]
├── follows: [E1, E2]
└── hides: [hidden-in-E1, hidden-in-E2, hidden-for-no-reason]

E1 (followee)
└── contains: [hidden-in-E1, E11]   # hidden first, then non-hidden

E2 (followee)
└── contains: [E21, hidden-in-E2]   # non-hidden first, then hidden

# The rest of these are leaves: just a title and an ID
R1 (ordinary child of R)
hidden-in-E1 (hidden, in E1's content)
hidden-in-E2 (hidden, in E2's content)
hidden-for-no-reason (hidden, NOT in any followee's content)
E11 (not hidden, in E1's content)
E21 (not hidden, in E2's content)
```
