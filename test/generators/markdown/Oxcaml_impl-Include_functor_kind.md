# Module `Oxcaml_impl.Include_functor_kind`

```ocaml
module Make (T : sig ... end) : sig ... end
```

A kind abbreviation reaching the functor through its argument. `T.k` links to the `k` declared before the `include functor`, which the wrapper the functor is applied to binds.

```ocaml
kind_ k = value mod portable
```

```ocaml
type inherited : k
```
