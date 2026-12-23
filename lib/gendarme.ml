exception Unimplemented_case
exception Unknown_field of string
exception Type_error
exception Unpack_error
exception Unknown_alt_default

type _ t = ..
type target = ..
type target += T__skip
type encoder = ..
type 'a ty = unit -> 'a t

module type M = sig
  type t
  val unpack : target -> t
  val pack : t -> target
  val marshal : ?v:'a -> 'a ty -> t
  val unmarshal : ?v:t -> 'a ty -> 'a
  val marshal_safe : ?v:'a -> 'a ty -> t
  val unmarshal_safe : ?v:t -> 'a ty -> 'a
end

module type S = sig
  include M
  val t : encoder
  val encode : ?v:'a -> 'a ty -> string
  val decode : ?v:string -> 'a ty -> 'a
end

module type F = sig
  include S
  module Make (_ : S) : sig
    include S
  end
end

type 'a o_lens = { o_fds: (encoder * string) list; o_get: 'a -> encoder * string -> target;
                   o_put: 'a -> encoder * string -> target -> 'a; o_def: 'a }

type 'a a_lens = { a_get: (module M) -> 'a -> target; a_put: (module M) -> target -> 'a }

type ('a, 'b) p_lens = { p_wit: 'b ty; p_get: 'a -> 'b; p_put: 'b -> 'a }

type _ t +=
  | Int: int t
  | Int32: int32 t
  | Int64: int64 t
  | Uint32: int32 t
  | Uint64: int64 t
  | Float: float t
  | Float32: int32 t
  | String: string t
  | Bool: bool t
  | List: 'a ty -> 'a list t
  | Option: 'a ty -> 'a option t
  | Tuple2: 'a ty * 'b ty -> ('a * 'b) t
  | Tuple3: 'a ty * 'b ty * 'c ty -> ('a * 'b * 'c) t
  | Tuple4: 'a ty * 'b ty * 'c ty * 'd ty -> ('a * 'b * 'c * 'd) t
  | Tuple5: 'a ty * 'b ty * 'c ty * 'd ty * 'e ty -> ('a * 'b * 'c * 'd * 'e) t
  | Tuple6: 'a ty * 'b ty * 'c ty * 'd ty * 'e ty * 'f ty -> ('a * 'b * 'c * 'd * 'e * 'f) t
  | Tuple7: 'a ty * 'b ty * 'c ty * 'd ty * 'e ty * 'f ty * 'g ty ->
              ('a * 'b * 'c * 'd * 'e * 'f * 'g) t
  | Tuple8: 'a ty * 'b ty * 'c ty * 'd ty * 'e ty * 'f ty * 'g ty * 'h ty ->
              ('a * 'b * 'c * 'd * 'e * 'f * 'g * 'h) t
  | Object: 'a o_lens -> 'a t
  | Alt: 'a a_lens -> 'a t
  | Proxy: ('a, 'b) p_lens -> 'a t
  | Map: 'a ty * 'b ty -> ('a * 'b) list t

let rec default : type a. a ty -> unit -> a = fun t () -> match t () with
  | Int -> 0
  | Int32 -> 0l
  | Int64 -> 0L
  | Uint32 -> 0l
  | Uint64 -> 0L
  | Float -> 0.
  | String -> ""
  | Bool -> false
  | List _ -> []
  | Option _ -> None
  | Tuple2 (a, b) -> (default a (), default b ())
  | Tuple3 (a, b, c) -> (default a (), default b (), default c ())
  | Tuple4 (a, b, c, d) -> (default a (), default b (), default c (), default d ())
  | Tuple5 (a, b, c, d, e) -> (default a (), default b (), default c (), default d (), default e ())
  | Tuple6 (a, b, c, d, e, f) ->
      (default a (), default b (), default c (), default d (), default e (), default f ())
  | Tuple7 (a, b, c, d, e, f, g) ->
      (default a (), default b (), default c (), default d (), default e (), default f (),
       default g ())
  | Tuple8 (a, b, c, d, e, f, g, h) ->
      (default a (), default b (), default c (), default d (), default e (), default f (),
       default g (), default h ())
  | Object { o_def; _ } -> o_def
  | Proxy { p_wit; p_put; _ } -> default p_wit () |> p_put
  | Map _ -> []
  | Alt _ -> raise Unknown_alt_default
  | _ -> raise Unimplemented_case

let get : type a. ?v:a -> a ty -> a = fun ?v t -> match v with
  | None -> default t ()
  | Some v -> v

let int () = Int
module Int = struct
  include Int
  let t = int
end

let int32 () = Int32
module Int32 = struct
  include Int32
  let t = int32
end

let int64 () = Int64
module Int64 = struct
  include Int64
  let t = int64
end

let uint32 () = Uint32
let uint64 () = Uint64

let float () = Float
module Float = struct
  include Float
  let t = float
end

let float32 () = Float32

let string () = String
module String = struct
  include String
  let t = string
end

let bool () = Bool
module Bool = struct
  include Bool
  let t = bool
end

let list a () = List a
module List = struct
  include List
  let t = list
end

let option a () = Option a
module Option = struct
  include Option
  let t = option
end

let tuple2 a b () = Tuple2 (a, b)
let pair = tuple2
let double = tuple2
let couple = tuple2
let tuple3 a b c () = Tuple3 (a, b, c)
let triple = tuple3
let tuple4 a b c d () = Tuple4 (a, b, c, d)
let quadruple = tuple4
let tuple5 a b c d e () = Tuple5 (a, b, c, d, e)
let quintuple = tuple5
let tuple6 a b c d e f () = Tuple6 (a, b, c, d, e, f)
let sextuple = tuple6
let tuple7 a b c d e f g () = Tuple7 (a, b, c, d, e, f, g)
let septuple = tuple7
let tuple8 a b c d e f g h () = Tuple8 (a, b, c, d, e, f, g, h)
let octuple = tuple8

let map a b () = Map (a, b)

let _map = map
module Map = struct
  include Map
  module type OrderedType = sig
    include OrderedType
    val t: t ty
  end
  module Make (Ord : OrderedType) = struct
    include Make (Ord)
    let t a () = Proxy { p_wit = _map Ord.t a; p_get = (fun m -> to_seq m |> List.of_seq);
                         p_put = (fun l -> List.to_seq l |> of_seq) }
  end
end

type 'a seq = 'a Seq.t
let seq a () = Proxy { p_wit = list a; p_get = List.of_seq; p_put = List.to_seq }
module Seq = struct
  include Seq
  let t = seq
end

type ('a, 'b) hashtbl = ('a, 'b) Hashtbl.t
let hashtbl a b () = Proxy { p_wit = map a b; p_get = (fun m -> Hashtbl.to_seq m |> List.of_seq);
                             p_put = (fun l -> List.to_seq l |> Hashtbl.of_seq) }
module Hashtbl = struct
  include Hashtbl
  module type HashedType = sig
    include HashedType
    val t: t ty
  end
  module type SeededHashedType = sig
    include SeededHashedType
    val t: t ty
  end
  module Make (H : HashedType) = struct
    include Make (H)
    let t a () = Proxy { p_wit = map H.t a; p_get = (fun m -> to_seq m |> List.of_seq);
                         p_put = (fun l -> List.to_seq l |> of_seq) }
  end
  module MakeSeeded (H : SeededHashedType) = struct
    include MakeSeeded (H)
    let t a () = Proxy { p_wit = map H.t a; p_get = (fun m -> to_seq m |> List.of_seq);
                         p_put = (fun l -> List.to_seq l |> of_seq) }
  end
  let t = hashtbl
end

module Set = struct
  include Set
  module type OrderedType = sig
    include OrderedType
    val t: t ty
  end
  module Make (Ord : OrderedType) = struct
    include Make (Ord)
    let t () = Proxy { p_wit = list Ord.t; p_get = elements; p_put = of_list }
  end
end

let marshal : type a b. (module M with type t = a) -> ?v:b -> b ty -> a
            = fun (module M) ?v ty -> match ty () with
  | Alt a -> a.a_get (module M) (get ?v ty) |> M.unpack
  | Proxy { p_wit; p_get; _ } -> M.marshal ?v:(Option.map p_get v) p_wit
  | _ -> raise Unimplemented_case

let unmarshal : type a b. (module M with type t = a) -> ?v:a -> b ty -> b
              = fun (module M) ?v ty -> match ty (), v with
  | Alt a, Some v -> M.pack v |> a.a_put (module M)
  | Proxy { p_wit; p_put; _ }, _ -> M.unmarshal ?v p_wit |> p_put
  | Map (a, b), _ -> pair a b |> list |> M.unmarshal ?v
  | _, None -> default ty ()
  | (Int | Int32 | Int64 | Uint32 | Uint64 | Float | Float32 | String | Bool | List _ | Option _
    | Tuple2 _ | Tuple3 _ | Tuple4 _ | Tuple5 _ | Tuple6 _ | Tuple7 _ | Tuple8 _ | Object _), _ ->
      raise Type_error
  | _, _ -> raise Unimplemented_case

let marshal_safe : type a b. (module M with type t = a) -> ?v:b -> b ty -> a
                 = fun (module M) ->
  marshal (module struct include M let marshal = marshal_safe let unmarshal = unmarshal_safe end)

let unmarshal_safe : type a b. (module M with type t = a) -> ?v:a -> b ty -> b
                   = fun (module M) ->
  unmarshal (module struct include M let marshal = marshal_safe let unmarshal = unmarshal_safe end)

let assoc e ?v o =
  let r = (fun () -> Object o) |> get ?v in
  List.filter_map (fun (e', k as x) ->
    if e = e'
    then let v = o.o_get r x in if v != T__skip then Some (k, o.o_get r x) else None
    else None) o.o_fds

let deassoc e o l = List.fold_left (fun r (field, v) -> o.o_put r (e, field) v) o.o_def l

let cast f v = try f v with _ -> raise Type_error

module Cast = struct
  module Option = struct
    let get o = cast Option.get o
  end
end

let to_string : type a. a ty -> a -> string = fun t -> match t () with
  | Int -> Int.to_string
  | Int32 -> Int32.to_string
  | Int64 -> Int64.to_string
  | Uint32 -> fun i -> Int32.unsigned_to_int i |> Cast.Option.get |> Int.to_string
  | Uint64 -> fun i -> Int64.unsigned_to_int i |> Cast.Option.get |> Int.to_string
  | Float -> Float.to_string
  | Float32 -> fun f -> Int32.float_of_bits f |> Float.to_string
  | String -> fun s -> s
  | Bool -> Bool.to_string
  | _ -> raise Unimplemented_case

let of_string : type a. a ty -> string -> a = fun t -> match t () with
  | Int -> cast int_of_string
  | Int32 -> cast Int32.of_string
  | Int64 -> cast Int64.of_string
  | Uint32 -> fun s -> cast int_of_string s |> Int32.of_int
  | Uint64 -> fun s -> cast int_of_string s |> Int64.of_int
  | Float -> cast Float.of_string
  | Float32 -> fun s -> cast Float.of_string s |> Int32.bits_of_float
  | String -> fun s -> s
  | Bool -> cast bool_of_string
  | _ -> raise Unimplemented_case
