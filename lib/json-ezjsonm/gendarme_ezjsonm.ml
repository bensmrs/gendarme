open Gendarme
[%%target.Json Ezjsonm.value]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | Int -> `Float (get ?v ty |> Float.of_int)
    | Float -> `Float (get ?v ty)
    | String -> `String (get ?v ty)
    | Bool -> `Bool (get ?v ty)
    | List a -> `A (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> get ?v ty |> Option.fold ~none:`Null ~some:(fun v -> marshal ~v a)
    | Empty_list -> `A []
    | [%tuple] -> `A [%v]
    | Object o -> `O (assoc t ?v o |> List.map (fun (k, v) -> (k, unpack v)))
    | Map (a, b) -> begin match a () with
        | Int -> `O (get ?v ty |> List.map (fun (k, v) -> (Int.to_string k, marshal ~v b)))
        | Float -> `O (get ?v ty |> List.map (fun (k, v) -> (Float.to_string k, marshal ~v b)))
        | String -> `O (get ?v ty |> List.map (fun (k, v) -> (k, marshal ~v b)))
        | Bool -> `O (get ?v ty |> List.map (fun (k, v) -> (Bool.to_string k, marshal ~v b)))
        | _ -> pair a b |> list |> marshal ?v
      end

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | Int, Some (`Float f) -> Float.to_int f
    | Int, Some (`Bool b) -> Bool.to_int b
    | Float, Some (`Float f) -> f
    | Float, Some (`Bool b) -> Bool.to_float b
    | String, Some (`String s) -> s
    | String, Some (`Float f) -> Float.to_string f
    | String, Some (`Bool b) -> Bool.to_string b
    | Bool, Some (`Bool b) -> b
    | List ty, Some (`A l) -> List.map (fun v -> unmarshal ~v ty) l
    | Empty_list, Some (`A []) -> []
    | Option _, Some `Null -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (`A [%v]) -> .
    | Object o, Some (`O l) -> List.map (fun (k, v) -> (k, pack v)) l |> deassoc t o
    | Map (a, b), Some (`O l) -> begin match a () with
        | Int -> List.map (fun (k, v) -> (cast int_of_string k, unmarshal ~v b)) l
        | Float -> List.map (fun (k, v) -> (cast Float.of_string k, unmarshal ~v b)) l
        | String -> List.map (fun (k, v) -> (k, unmarshal ~v b)) l
        | Bool -> List.map (fun (k, v) -> (cast bool_of_string k, unmarshal ~v b)) l
        | _ -> raise Unimplemented_case
      end
end

let encode ?v ty = marshal ?v ty |> Ezjsonm.value_to_string
let decode ?v = unmarshal ?v:(Option.map Ezjsonm.value_from_string v)
