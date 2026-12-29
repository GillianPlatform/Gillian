open Gil_syntax
open Monadic

type index_mode = Static | Dynamic

module type PMapImpl = sig
  module Entry : MyMonadicSMemory.S

  type t [@@deriving yojson]

  val find_opt_unsafe : t -> Expr.t -> Entry.t option
  val mode : index_mode
  val make_fresh : unit -> Expr.t Delayed.t
  val default_instantiation : Expr.t list
  val validate_index : Expr.t -> Expr.t option Delayed.t
  val get : t -> Expr.t -> (Expr.t * Entry.t) option Delayed.t

  (** Replace the binding at one resolved key, removing it if empty. *)
  val set : Expr.t -> Entry.t -> t -> t

  val empty : t
  val fold : (Expr.t -> Entry.t -> 'a -> 'a) -> t -> 'a -> 'a
  val for_all : (Entry.t -> bool) -> t -> bool
  val compose : t -> t -> t Delayed.t
  val substitution : Engine.Symbolic.Subst.t -> t -> t Delayed.t
end

type ('map, 'entry) binding = { map : 'map; key : Expr.t; entry : 'entry }

module type CommonPMapType = sig
  include MyMonadicSMemory.S
  module Entry : MyMonadicSMemory.S

  (** A dynamic lookup may extend [binding.map] with a new entry. *)
  val get : t -> Expr.t -> ((t, Entry.t) binding, err_t) result Delayed.t

  (** Run the callback on each resolved key and entry. Each successful result
      replaces that binding in the map returned by lookup. [lookup_error]
      translates lookup errors into the callback's error type. *)
  val update :
    t ->
    Expr.t ->
    lookup_error:(err_t -> 'e) ->
    (Expr.t -> Entry.t -> (Entry.t * 'a, 'e) result Delayed.t) ->
    (t * 'a, 'e) result Delayed.t
end

module type OpenPMapType = sig
  include CommonPMapType

  (** Instantiate an entry at an already validated allocation key. Return the
      updated map and the outputs of [Entry.instantiate]. *)
  val alloc_at : t -> Expr.t -> Expr.t list -> (t * Expr.t list) Delayed.t
end

module type PMapType = sig
  include CommonPMapType

  val domain_add : Expr.t -> t -> t Delayed.t
end

module Make
    (I_Cons : functor (S : MyMonadicSMemory.S) -> PMapImpl with module Entry = S)
    (S : MyMonadicSMemory.S) :
  PMapType with module Entry = S and type t = I_Cons(S).t * Expr.t option

module MakeOpen
    (I_Cons : functor (S : MyMonadicSMemory.S) -> PMapImpl with module Entry = S)
    (S : MyMonadicSMemory.S) :
  OpenPMapType with module Entry = S and type t = I_Cons(S).t

module type PMapIndex = sig
  val mode : index_mode
  val is_valid_index : Expr.t -> Expr.t option Delayed.t
  val make_fresh : unit -> Expr.t Delayed.t
  val default_instantiation : Expr.t list
end

module LocationIndex : PMapIndex
module StringIndex : PMapIndex
module IntegerIndex : PMapIndex

type 'e t_base_sat := 'e MyUtils.ExpMap.t
type 'e t_base_ent := 'e MyUtils.ExpMapEnt.t
type 'e t_split_sat := 'e MyUtils.ExpMap.t * 'e MyUtils.ExpMap.t
type 'e t_split_ent := 'e MyUtils.ExpMapEnt.t * 'e MyUtils.ExpMapEnt.t
type 'e t_aloc := 'e MyUtils.SMap.t

module BaseImplSat : functor (I : PMapIndex) (S : MyMonadicSMemory.S) ->
  PMapImpl with type t = S.t t_base_sat and module Entry = S

module BaseImplEnt : functor (I : PMapIndex) (S : MyMonadicSMemory.S) ->
  PMapImpl with type t = S.t t_base_ent and module Entry = S

module SplitImplSat : functor (I : PMapIndex) (S : MyMonadicSMemory.S) ->
  PMapImpl with type t = S.t t_split_sat and module Entry = S

module SplitImplEnt : functor (I : PMapIndex) (S : MyMonadicSMemory.S) ->
  PMapImpl with type t = S.t t_split_ent and module Entry = S

module ALocImpl : functor (S : MyMonadicSMemory.S) ->
  PMapImpl with type t = S.t t_aloc and module Entry = S
