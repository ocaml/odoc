type a = int

type t = <
  foo : int; (** The foo method. *)
  bar : float;
  baz : a; (** Refers to {!a}. *)
>

type v = < y : int >
