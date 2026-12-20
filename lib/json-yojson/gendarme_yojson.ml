open Gendarme
[%%target.Json Yojson.Safe.t]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | Int -> `Int (get ?v ty)
    | Float -> `Float (get ?v ty)
    | String -> `String (get ?v ty)
    | Bool -> `Bool (get ?v ty)
    | List a -> `List (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> get ?v ty |> Option.fold ~none:`Null ~some:(fun v -> marshal ~v a)
    | Empty_list -> `List []
    | [%tuple] -> `List [%v]
    | Object o -> `Assoc (assoc t ?v o |> List.map (fun (k, v) -> (k, unpack v)))
    | Map (a, b) -> begin match a () with
        | Int -> `Assoc (get ?v ty |> List.map (fun (k, v) -> (Int.to_string k, marshal ~v b)))
        | Float -> `Assoc (get ?v ty |> List.map (fun (k, v) -> (Float.to_string k, marshal ~v b)))
        | String -> `Assoc (get ?v ty |> List.map (fun (k, v) -> (k, marshal ~v b)))
        | Bool -> `Assoc (get ?v ty |> List.map (fun (k, v) -> (Bool.to_string k, marshal ~v b)))
        | _ -> pair a b |> list |> marshal ?v
      end

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | Int, Some (`Int i) -> i
    | Int, Some (`Bool b) -> Bool.to_int b
    | Float, Some (`Float f) -> f
    | Float, Some (`Int i) -> Float.of_int i
    | Float, Some (`Bool b) -> Bool.to_float b
    | String, Some (`String s) -> s
    | String, Some (`Int i) -> Int.to_string i
    | String, Some (`Float f) -> Float.to_string f
    | String, Some (`Bool b) -> Bool.to_string b
    | Bool, Some (`Bool b) -> b
    | List ty, Some (`List l) -> List.map (fun v -> unmarshal ~v ty) l
    | Empty_list, Some (`List []) -> []
    | Option _, Some `Null -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (`List [%v]) -> .
    | Object o, Some (`Assoc l) -> List.map (fun (k, v) -> (k, pack v)) l |> deassoc t o
    | Map (a, b), Some (`Assoc l) -> begin match a () with
        | Int -> List.map (fun (k, v) -> (cast int_of_string k, unmarshal ~v b)) l
        | Float -> List.map (fun (k, v) -> (cast Float.of_string k, unmarshal ~v b)) l
        | String -> List.map (fun (k, v) -> (k, unmarshal ~v b)) l
        | Bool -> List.map (fun (k, v) -> (cast bool_of_string k, unmarshal ~v b)) l
        | _ -> raise Unimplemented_case
      end
end

let encode ?v ty = marshal ?v ty |> Yojson.Safe.to_string
let decode ?v = unmarshal ?v:(Option.map Yojson.Safe.from_string v)
