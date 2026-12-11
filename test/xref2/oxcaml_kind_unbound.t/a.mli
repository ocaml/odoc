module M : sig
  kind_ mk = value mod contended
end

open M

type o : mk

type b : immediate
