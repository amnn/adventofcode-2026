(** Directed Graphs

    This library provides a functor implementing a directed graph data
    structure. The functor is parameterized on the node type, (which must be
    hashable), and graphs are generic over the edge type.

    Nodes are unique (the graph can have at most instance of a node inserted
    into it) and edges are directed but not unique (the graph can have multiple
    edges between the same two nodes). *)
module Make : (N : Hashtbl.HashedType) -> sig
  type n = N.t
  type 'e t

  val make : unit -> 'e t
  (** [make ()] creates a new empty graph. *)

  val size : 'e t -> int
  (** [size g] returns the number of nodes in the graph [g]. *)

  val nodes : 'e t -> n Seq.t
  (** [nodes g] returns a sequence of all nodes in the graph [g]. *)

  val neighbours : 'e t -> n -> ('e * n) list
  (** [neighbours g a] returns the list of nodes and their edges [b] such that
      there is an edge [a -> b] in the graph [g]. *)

  val add : 'e t -> n -> 'e -> n -> unit
  (** [add g a e b] adds a directed edge [a -> b] to the graph [g], with label
      [e]. *)
end
