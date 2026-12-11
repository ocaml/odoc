kind_ k = value mod portable

type t1 : value non_pointer

type t2 : k non_pointer

type t3 : (value mod portable) non_pointer

type t4 : any non_null separable

module Hidden__ : sig
  kind_ hk = value mod contended

  kind_ hv = value_or_null
end

type h1 : Hidden__.hk non_pointer

type h2 : Hidden__.hv non_null
