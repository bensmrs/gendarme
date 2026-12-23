open Gendarme
[%%target.Msgpack Msgpck.t]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | Int -> Int (get ?v ty)
    | Int32 -> Int32 (get ?v ty)
    | Int64 -> Int64 (get ?v ty)
    | Uint32 -> Uint32 (get ?v ty)
    | Uint64 -> Uint64 (get ?v ty)
    | Float -> Float (get ?v ty)
    | Float32 -> Float32 (get ?v ty)
    | String -> String (get ?v ty)
    | Bool -> Bool (get ?v ty)
    | List a -> List (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> get ?v ty |> Option.fold ~none:Msgpck.Nil ~some:(fun v -> marshal ~v a)
    | [%tuple] -> List [%v]
    | Object o -> Map (assoc t ?v o |> List.map (fun (k, v) -> (Msgpck.String k, unpack v)))
    | Map (a, b) -> Map (get ?v ty |> List.map (fun (k, v) -> (marshal ~v:k a, marshal ~v b)))

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | Int, Some (Int i) -> i
    | Int, Some (Int32 i) -> Int32.to_int i
    | Int, Some (Int64 i) -> Int64.to_int i
    | Int, Some (Uint32 i) -> Int32.unsigned_to_int i |> Cast.Option.get
    | Int, Some (Uint64 i) -> Int64.unsigned_to_int i |> Cast.Option.get
    | Int, Some (Bool b) -> Bool.to_int b
    | Int32, Some (Int i) -> Int32.of_int i
    | Int32, Some (Int32 i) -> i
    | Int32, Some (Bool b) -> Bool.to_int b |> Int32.of_int
    | Int64, Some (Int i) -> Int64.of_int i
    | Int64, Some (Int32 i) -> Int64.of_int32 i
    | Int64, Some (Int64 i) -> i
    | Int64, Some (Uint32 i) -> Int32.unsigned_to_int i |> Cast.Option.get |> Int64.of_int
    | Int64, Some (Bool b) -> Bool.to_int b |> Int64.of_int
    | Uint32, Some (Int i) -> Int32.of_int i
    | Uint32, Some (Uint32 i) -> i
    | Uint32, Some (Bool b) -> Bool.to_int b |> Int32.of_int
    | Uint64, Some (Int i) -> Int64.of_int i
    | Uint64, Some (Uint32 i) -> Int32.unsigned_to_int i |> Cast.Option.get |> Int64.of_int
    | Uint64, Some (Uint64 i) -> i
    | Uint64, Some (Bool b) -> Bool.to_int b |> Int64.of_int
    | Float, Some (Float f) -> f
    | Float, Some (Float32 i) -> Int32.float_of_bits i
    | Float, Some (Int i) -> Float.of_int i
    | Float, Some (Int32 i) -> Int32.to_float i
    | Float, Some (Int64 i) -> Int64.to_float i
    | Float, Some (Uint32 i) -> Int32.unsigned_to_int i |> Cast.Option.get |> Float.of_int
    | Float, Some (Uint64 i) -> Int64.unsigned_to_int i |> Cast.Option.get |> Float.of_int
    | Float, Some (Bool b) -> Bool.to_float b
    | Float32, Some (Float f) -> Int32.bits_of_float f
    | Float32, Some (Float32 i) -> i
    | Float32, Some (Int i) -> Float.of_int i |> Int32.bits_of_float
    | Float32, Some (Int32 i) -> Int32.(to_float i |> bits_of_float)
    | Float32, Some (Int64 i) -> Int64.to_float i |> Int32.bits_of_float
    | Float32, Some (Uint32 i) ->
        Int32.(unsigned_to_int i |> Cast.Option.get |> Float.of_int |> bits_of_float)
    | Float32, Some (Uint64 i) ->
        Int64.unsigned_to_int i |> Option.get |> Float.of_int |> Int32.bits_of_float
    | Float32, Some (Bool b) -> Bool.to_float b |> Int32.bits_of_float
    | String, Some (String s) -> s
    | String, Some (Int i) -> Int.to_string i
    | String, Some (Int32 i) -> Int32.to_string i
    | String, Some (Int64 i) -> Int64.to_string i
    | String, Some (Uint32 i) -> Int32.unsigned_to_int i |> Cast.Option.get |> Int.to_string
    | String, Some (Uint64 i) -> Int64.unsigned_to_int i |> Cast.Option.get |> Int.to_string
    | String, Some (Float f) -> Float.to_string f
    | String, Some (Float32 i) -> Int32.float_of_bits i |> Float.to_string
    | String, Some (Bool b) -> Bool.to_string b
    | Bool, Some (Bool b) -> b
    | List ty, Some (List l) -> List.map (fun v -> unmarshal ~v ty) l
    | Option _, Some Nil -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (List [%v]) -> .
    | Object o, Some (Map l) -> List.map (fun (k, v) -> match k with
        | Msgpck.String s -> (s, pack v)
        | _ -> raise Unimplemented_case) l |> deassoc t o
    | Map (a, b), Some (Map l) -> List.map (fun (k, v) -> (unmarshal ~v:k a, unmarshal ~v b)) l
end

let encode ?v ty = marshal ?v ty |> Msgpck.String.to_string |> Bytes.to_string
let read_single s =
  let (i, v) = Msgpck.String.read s in
  if i = String.length s then v else raise Type_error
let decode ?v = unmarshal ?v:(Option.map read_single v)
