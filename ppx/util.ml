(** This module provides helper functions for [ppx_marshal] *)

open Ppxlib
open Ast_builder.Default

(** Generate an attribute to ignore the given warning ID *)
let ignore_warn ~loc warn =
  attribute ~loc ~name:(Loc.make ~loc "warning")
            ~payload:(PStr [pstr_eval ~loc (estring ~loc ("-" ^ Int.to_string warn)) []])

(** Generate an attribute triggering a warning *)
let warn ~loc ?(prefix="@@marshal") str =
  attribute ~loc ~name:(Loc.make ~loc "ppwarning")
            ~payload:(PStr [pstr_eval ~loc (estring ~loc ("[" ^ prefix ^ "] " ^ str)) []])

(** Generate a function with an unlabeled argument *)
let fun_' ~loc = pexp_fun ~loc Nolabel None

(** Generate a function with an unlabeled argument variable *)
let fun_ ~loc arg = pvar ~loc arg |> fun_' ~loc

(** Generate a function with an unlabeled unpacked module variable *)
let fun_m ~loc arg = Some arg |> Loc.make ~loc |> ppat_unpack ~loc |> fun_' ~loc

(** Generate a longident Loc.t from a string *)
let lident_t ~loc x = lident x |> Loc.make ~loc

(** Generate a longident Loc.t from a string Loc.t *)
let lident_t' x = lident x.txt |> Loc.make ~loc:x.loc

(** Generate a dotted longident Loc.t *)
let dot_t ~loc l =
  let rec dot_t_rec = function
    | [] -> failwith "Unreachable"
    | hd::[] -> lident hd
    | hd::tl -> Ldot (dot_t_rec tl, hd) in
  List.rev l |> dot_t_rec |> Loc.make ~loc

(** Generate a dotted expression *)
let dot ~loc l = dot_t ~loc l |> pexp_ident ~loc

(** Generate a function application to unlabelled args *)
let apply ~loc name args = List.map (fun arg -> (Nolabel, arg)) args |> pexp_apply ~loc name

(** Generate a function application in the form [f ~v arg] *)
let apply_v ~loc name arg arg' = pexp_apply ~loc name [(Labelled "v", arg); (Nolabel, arg')]

(** Generate a simple expression or a tuple, depending on the argument size *)
let tuple_e ~loc = function
  | [] -> failwith "tuple_e"
  | hd::[] -> hd
  | l -> pexp_tuple ~loc l

(** Generate a construct-like expression cleverly *)
let cstr_e ~loc f = function
  | [] -> f None
  | l -> Some (tuple_e ~loc l) |> f

(** Generate a construct expression a bit more cleverly *)
let construct_e ~loc name = pexp_construct ~loc (lident_t ~loc name) |> cstr_e ~loc

(** Generate a variant pattern a bit more cleverly *)
let variant_e ~loc name = pexp_variant ~loc name |> cstr_e ~loc

(** Generate a simple pattern or a tuple, depending on the argument size *)
let tuple_p ~loc = function
  | [] -> failwith "tuple_p"
  | hd::[] -> hd
  | l -> ppat_tuple ~loc l

(** Generate a construct-like pattern cleverly *)
let cstr_p ~loc f = function
  | [] -> f None
  | l -> Some (tuple_p ~loc l) |> f

(** Generate a construct pattern a bit more cleverly *)
let construct_p ~loc name = ppat_construct ~loc (lident_t ~loc name) |> cstr_p ~loc

(** Generate a variant pattern a bit more cleverly *)
let variant_p ~loc name = ppat_variant ~loc name |> cstr_p ~loc

(** Generate a simple type or a tuple, depending on the argument size *)
let tuple_t ~loc = function
  | [] -> failwith "tuple_p"
  | hd::[] -> hd
  | l -> ptyp_tuple ~loc l

(** Error generators *)
let err = Location.error_extensionf "[%s] %s"
let eerr f ~loc str = f ~loc str |> pexp_extension ~loc
let err_ma = err "@@marshal"
let eerr_ma = eerr err_ma
let terr_ma ~loc str = err_ma ~loc str |> ptyp_extension ~loc
let err_me = err "%marshal"
let eerr_me = eerr err_me
let serr f ~loc str =
  let payload = f ~loc str in
  pstr_extension ~loc payload []

(** Build a list cons *)
let cons ~loc hd tl = construct_e ~loc "::" [hd; tl]

(** Capitalize a string *)
let cap = String.capitalize_ascii

(** Uncapitalize a string *)
let uncap = String.uncapitalize_ascii

(** Gendarmize a module name *)
let gendarmize m = "Gendarme_" ^ uncap m

(** Wrap a value into a unit function *)
let wrap ~loc = pexp_fun ~loc Nolabel None (construct_p ~loc "()" [])

(** Unwrap a previously wrapped function *)
let unwrap ~loc e = pexp_apply ~loc e [Nolabel, construct_e ~loc "()" []]

(** Generate a let expression *)
let let' ~loc flag pat expr = pexp_let ~loc flag [value_binding ~loc ~pat ~expr]

(** Default guard *)
let guard = None

(** Generate a raise expression *)
let raise_ ~loc name args = apply ~loc (evar ~loc "raise") [construct_e ~loc name args]

(** Strip a [marshal.] prefix from a located string *)
let unmarshalize attr_name = match String.split_on_char '.' attr_name.txt with
  | "marshal"::tl -> String.concat "." tl |> lident_t ~loc:attr_name.loc
  | _ -> lident_t' attr_name

(** Generate a warning attribute from an error extension node *)
let attr_of_err ({ loc; _ }, payload) =
  let payload = match payload with
    | PStr [e] -> PStr [{ e with pstr_loc = loc }]
    | _ -> payload in
  attribute ~loc ~name:(Loc.make ~loc "ppwarning") ~payload

(** Generate a concrete type declaration *)
let typedecl ~loc name t =
  type_declaration ~loc ~name:(Loc.make ~loc name) ~params:[] ~cstrs:[] ~kind:Ptype_abstract
                   ~private_:Public ~manifest:(Some t)
