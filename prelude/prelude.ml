(** Monomorphic comparison prelude.

    Opened across libraries via [(-open Prelude -alert ++poly)] so accidental
    polymorphic comparisons ([=], [<], [min], [max], [compare]) become compile
    errors and polymorphic stdlib helpers ([Hashtbl.create], [List.mem], ...)
    become alert errors.

    Use type-specific modules ([String.equal], [Int64.equal], [Int32.equal],
    [Char.equal], [Bool.equal], [Float.min], [Hashtbl.Make], ...) or float
    operators ([=.], [<>.], [<.], [<=.], [>.], [>=.]). When polymorphic
    equality/hashing is genuinely intended on cold paths, reach for [Poly.*]. *)

module Poly = struct
  external ( = ) : 'a -> 'a -> bool = "%equal"
  external ( <> ) : 'a -> 'a -> bool = "%notequal"
  external ( < ) : 'a -> 'a -> bool = "%lessthan"
  external ( <= ) : 'a -> 'a -> bool = "%lessequal"
  external ( > ) : 'a -> 'a -> bool = "%greaterthan"
  external ( >= ) : 'a -> 'a -> bool = "%greaterequal"
  external compare : 'a -> 'a -> int = "%compare"

  let min = Stdlib.min
  let max = Stdlib.max

  module Hashtbl = Stdlib.Hashtbl
  module List = Stdlib.List
  module Array = Stdlib.Array
end

external ( = ) : int -> int -> bool = "%equal"
external ( <> ) : int -> int -> bool = "%notequal"
external ( < ) : int -> int -> bool = "%lessthan"
external ( <= ) : int -> int -> bool = "%lessequal"
external ( > ) : int -> int -> bool = "%greaterthan"
external ( >= ) : int -> int -> bool = "%greaterequal"
external compare : int -> int -> int = "%compare"

let[@inline always] min (a : int) (b : int) : int = if a <= b then a else b
let[@inline always] max (a : int) (b : int) : int = if a >= b then a else b

external ( =. ) : float -> float -> bool = "%equal"
external ( <>. ) : float -> float -> bool = "%notequal"
external ( <. ) : float -> float -> bool = "%lessthan"
external ( <=. ) : float -> float -> bool = "%lessequal"
external ( >. ) : float -> float -> bool = "%greaterthan"
external ( >=. ) : float -> float -> bool = "%greaterequal"

module Hashtbl = struct
  include Stdlib.Hashtbl

  include (
    struct
      let create = Stdlib.Hashtbl.create
      let hash = Stdlib.Hashtbl.hash
      let seeded_hash = Stdlib.Hashtbl.seeded_hash
      let hash_param = Stdlib.Hashtbl.hash_param
      let seeded_hash_param = Stdlib.Hashtbl.seeded_hash_param
    end :
      sig
        val create : ?random:bool -> int -> ('a, 'b) Stdlib.Hashtbl.t
        [@@alert poly "Use Hashtbl.Make or Poly.Hashtbl.create"]

        val hash : 'a -> int
        [@@alert poly "Use a type-specific hash or Poly.Hashtbl.hash"]

        val seeded_hash : int -> 'a -> int
        [@@alert poly "Use a type-specific hash or Poly.Hashtbl.seeded_hash"]

        val hash_param : int -> int -> 'a -> int
        [@@alert poly "Use a type-specific hash or Poly.Hashtbl.hash_param"]

        val seeded_hash_param : int -> int -> int -> 'a -> int
        [@@alert
          poly "Use a type-specific hash or Poly.Hashtbl.seeded_hash_param"]
      end)
end

module List = struct
  include Stdlib.List

  include (
    struct
      let mem = Stdlib.List.mem
      let assoc = Stdlib.List.assoc
      let assoc_opt = Stdlib.List.assoc_opt
      let mem_assoc = Stdlib.List.mem_assoc
      let remove_assoc = Stdlib.List.remove_assoc
    end :
      sig
        val mem : 'a -> 'a list -> bool
        [@@alert poly "Use List.exists / memq or Poly.List.mem"]

        val assoc : 'a -> ('a * 'b) list -> 'b
        [@@alert poly "Use List.find_map / assq or Poly.List.assoc"]

        val assoc_opt : 'a -> ('a * 'b) list -> 'b option
        [@@alert poly "Use List.find_map / assq_opt or Poly.List.assoc_opt"]

        val mem_assoc : 'a -> ('a * 'b) list -> bool
        [@@alert poly "Use List.exists / mem_assq or Poly.List.mem_assoc"]

        val remove_assoc : 'a -> ('a * 'b) list -> ('a * 'b) list
        [@@alert poly "Use List.filter / remove_assq or Poly.List.remove_assoc"]
      end)
end

module Array = struct
  include Stdlib.Array

  include (
    struct
      let mem = Stdlib.Array.mem
    end :
      sig
        val mem : 'a -> 'a array -> bool
        [@@alert poly "Use Array.exists / memq or Poly.Array.mem"]
      end)
end
