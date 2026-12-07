module Make (N : Hashtbl.HashedType) = struct
  module Ntbl = Hashtbl.Make (N)

  type n = N.t
  type t = n list Ntbl.t

  let make () = Ntbl.create 16
  let size = Ntbl.length
  let nodes = Ntbl.to_seq_keys
  let neighbours g a = Ntbl.find_opt g a |> Option.value ~default:[]
  let add g a b = Ntbl.replace g a (b :: neighbours g a)
end
