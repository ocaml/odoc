
# Module `Include_functor_kind.Make`

A kind abbreviation reaching the functor through its argument. `T.k` links to the `k` declared before the `include functor`, which the wrapper the functor is applied to binds.


## Parameters

```ocaml
module T : sig ... end
```

## Signature

```ocaml
type inherited : T.k
```