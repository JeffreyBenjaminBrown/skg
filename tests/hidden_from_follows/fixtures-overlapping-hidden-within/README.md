# Overlapping Hidden Within

Tests behavior when a hidden node is in multiple followees' content.

## Graph Structure

```
R (follower)
├── contains: [R1]
├── follows: [E1, E2]
└── hides: [H]

E1 (followee)
└── contains: [H]

E2 (followee)
└── contains: [H]

# Bare leaves
H
R1
```
