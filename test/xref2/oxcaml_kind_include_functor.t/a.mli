module Of_functor : sig
  module Make (T : sig kind_ k end) : sig
    type inherited : T.k
  end

  kind_ k = value mod portable

  include functor module type of Make
end

module Of_module_type : sig
  module type Make = functor (X : sig kind_ k end) -> sig
    type inherited : X.k
  end

  kind_ k = value mod portable

  include functor Make
end
