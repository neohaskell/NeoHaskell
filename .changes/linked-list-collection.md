---
group: platform
component: Framework
impact: compatible
category: Added
---

## Summary

You can now use the same `Collection` functions on linked lists and arrays.
For example, `LinkedList.range 1 4 |> Collection.slice 1 3` returns `[2,3]`.
Existing `LinkedList` calls keep their behavior.
