type a [@@ocaml.alert deprecated "a is deprecated"]

type b = int [@@ocaml.deprecated "b is deprecated"]

class c : object end [@@ocaml.deprecated "c is deprecated"]

class type d = object end [@@ocaml.deprecated "d is deprecated"]
