# Hidden Without But None Within

Tests that `HiddenOutsideOfFollowPartnersFolder` appears when a hidden node is NOT in any followee's content.

## Graph Structure

```
R (follower)
├── contains: [R1]
├── follows: [E1, E2]
└── hides: [H]

E1 # no relationships but 'contains'
└── E11
└── E12
    └── E121

# Everything else is a bare leaf:
E11, E12, E121, E2, R1, H
```
