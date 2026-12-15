type 'a elt = int * 'a

include Pqueue.MakeMinPoly (struct
  type 'a t = 'a elt

  let compare (a, _) (b, _) = compare a b
end)
