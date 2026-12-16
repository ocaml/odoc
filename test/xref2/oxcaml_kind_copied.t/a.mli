module X : sig
  kind_ sk = value mod contended
end

module type S = sig
  kind_ sk = value mod portable

  type t : sk
end

module F (X : S) : sig
  type t : X.sk
end

module Arg : S

module App : module type of F (Arg)

module type T = S with type t = int

external id : ('a : X.sk). 'a -> 'a = "%identity"
