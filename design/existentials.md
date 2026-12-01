# existential types are hard to type check
An opened existential is a skolem that lives in the block where `open`
appears, plus nested blocks. Parent and sibling blocks can't use it.

## The scope that opens the existential type can't return it
Each `Block` exit checks its tail-result type for skolems opened in that
block or below, and the function exit checks the body type the same way.

## Unification variables from outside the opening scope can't be unified with types
Each block entry snapshots `next_unif`. On exit, every variable bound
before that snapshot is checked for skolems opened inside the block.
Same-block variables are never checked, so uses after the `open` work.
Alpha skolems from unifying `any`/`func` types are never recorded, so
they pass through the check untouched.
