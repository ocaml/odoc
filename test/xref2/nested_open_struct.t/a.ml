open struct
  open struct
    module H = struct
      type a = [ `A | `B ]
      type 'x t = int constraint 'x = [< a ]
    end
  end

  type 'x t = 'x H.t
end

type 'x u = 'x t
