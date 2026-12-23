(** This module provides the PPX developer-facing preprocessors for Gendarme *)

open Ppxlib
open Ast_builder.Default
open Util_ext
open Compat_ext

(** Generate a structure error node *)
let err ~loc msg =
  [pstr_extension ~loc (Location.error_extensionf ~loc "[%s] %s" "%%marshal.target" msg) []]

(** Generate a signature error node *)
let err' ~loc msg =
  [psig_extension ~loc (Location.error_extensionf ~loc "[%s] %s" "%%marshal.target" msg) []]

(** Rewrite the extension node to declare the encoder *)
let process ~partial loc lid arg_loc arg =
  (* Helper functions *)
  let l x = Loc.make ~loc x in
  let al x = Loc.make ~loc:arg_loc x in
  let v = pstr_value ~loc Nonrecursive in
  let larg = lident ("%" ^ arg) |> al in
  let m ~loc name expr =
    let expr = pmod_structure ~loc expr in
    module_binding ~loc ~name:(l (Some name)) ~expr |> pstr_module ~loc in
  let d n n' = Ldot (lident n, n') |> l in

  (* type Gendarme.target += %Mod of t *)
  let kind = ekind [ptyp_constr ~loc lid []] in
  let constructors = [extension_constructor ~loc ~name:(al ("%" ^ arg)) ~kind] in
  let ext = text ~loc ~path:(d "Gendarme" "target") ~constructors |> pstr_typext ~loc in

  (* type Gendarme.encoder += Mod *)
  let kind = ekind [] in
  let path = d "Gendarme" "encoder" in
  let constructors = [extension_constructor ~loc ~name:(al arg) ~kind] in
  let constructors = match partial with
    | false -> constructors
    | true ->
        (* type Gendarme.encoder += Mod__ of Gendarme.encoder *)
        let kind = ekind [ptyp_constr ~loc path []] in
        extension_constructor ~loc ~name:(al (arg ^ "__")) ~kind :: constructors in
  let ext' = text ~loc ~path ~constructors |> pstr_typext ~loc in

  (* type t = ty *)
  let decl = ptyp_constr ~loc lid [] |> tdecl ~loc ~name:(l "t") in
  let t_def = pstr_type ~loc Recursive [decl] in

  (* let t = Mod *)
  let pat = l "t" |> ppat_var ~loc in
  let expr = pexp_construct ~loc (d "Prelude" arg) None in
  let t_def' = v [value_binding ~loc ~pat ~expr] in

  (* let pack = ... *)
  let vpat = l "%v" |> ppat_var ~loc in
  let vexp = lident "%v" |> l |> pexp_ident ~loc in
  let expr = Some vexp |> pexp_construct ~loc larg |> fun_' ~loc vpat in
  let pack_def = v [value_binding ~loc ~pat:(l "pack" |> ppat_var ~loc) ~expr] in

  (* let unpack = ... *)
  let expr = pexp_function ~loc [
    case ~lhs:(Some vpat |> ppat_construct ~loc larg) ~guard:None ~rhs:vexp;
    case ~lhs:(ppat_any ~loc) ~guard:None
         ~rhs:(pexp_apply ~loc (lident "raise" |> l |> pexp_ident ~loc)
                 [Nolabel, pexp_construct ~loc (d "Gendarme" "Unpack_error") None])
  ] in
  let unpack_def = v [value_binding ~loc ~pat:(ppat_var ~loc (l "unpack")) ~expr] in

  let eexpr = [t_def; t_def'; pack_def; unpack_def] in
  let eexpr = match partial with
    | false -> eexpr
    | true -> (* In this case, we add a functor Make so that our encoder functor can use it *)
        (* type t = t *)
        let decl = ptyp_constr ~loc (lident "t" |> l) [] |> tdecl ~loc ~name:(l "t") in
        let t_def = pstr_type ~loc Nonrecursive [decl] in

        (* let t = Mod__ %D.t *)
        let expr = pexp_construct ~loc (d "Prelude" (arg ^ "__"))
                                       (Some (d "%D" "t" |> pexp_ident ~loc)) in
        let t_def' = v [value_binding ~loc ~pat ~expr] in

        (* let pack = pack *)
        let pack_def = alias ~loc "pack" "pack" in

        (* let unpack = unpack *)
        let unpack_def = alias ~loc "unpack" "unpack" in

        let expr =
          pmod_structure ~loc [t_def; t_def'; pack_def; unpack_def]
          |> pmod_functor ~loc (Named (Some "%D" |> l, mtid ~loc "Gendarme" "S")) in

        eexpr @ [module_binding ~loc ~name:(l (Some "Make")) ~expr |> pstr_module ~loc] in

  [ext; m ~loc "Prelude" [ext']; m ~loc "E" eexpr]

(** Handle PPX arguments *)
let declare_target ~loc ~path:_ ~arg ~partial lid = match arg with
  | Some ({ txt = Lident arg; loc = arg_loc }) -> process ~partial loc lid arg_loc arg
  | Some { loc; _ } -> err ~loc "expected a valid non-prefixed constructor"
  | None -> err ~loc "expected a constructor"

(** Declare the extensions *)
let declare_target_ext =
  List.map
    (fun (name, partial) ->
       declare_target ~partial
       |> Extension.(declare_inline_with_path_arg name Context.structure_item)
            Ast_pattern.(pstr (pstr_eval (pexp_ident __') nil ^:: nil)))
    [("marshal.target", false); ("marshal.target.partial", true)]

(** Rewrite the extension node to declare the encoder signature *)
let process' ~partial loc lid arg_loc arg =
  let l x = Loc.make ~loc x in
  let path = Ldot (lident "Gendarme", "encoder") |> l in
  let cons = [Pwith_type (lident "t" |> l,
                          ptyp_constr ~loc lid [] |> tdecl ~loc ~name:(l "t"))] in
  let constructor = extension_constructor ~loc:arg_loc ~name:(l arg) ~kind:(ekind []) in
  let (constructors, sig_) = match partial with
    | false -> ([constructor], "S")
    | true ->
        let kind = ekind [ptyp_constr ~loc (Ldot (lident "Gendarme", "encoder") |> l) []] in
        ([constructor; extension_constructor ~loc:arg_loc ~name:(l (arg ^ "__")) ~kind], "F") in
  let type_ = pmty_signature ~loc [psig_typext ~loc (text ~loc ~path ~constructors)] in
  [psig_include ~loc (pmty_with ~loc (mtid ~loc "Gendarme" sig_) cons |> include_infos ~loc);
   psig_module ~loc (module_declaration ~loc ~name:(Some "Prelude" |> l) ~type_)]

(** Handle PPX arguments *)
let declare_target' ~partial ~loc ~path:_ ~arg lid = match arg with
  | Some ({ txt = Lident arg; loc = arg_loc }) -> process' ~partial loc lid arg_loc arg
  | Some { loc; _ } -> err' ~loc "expected a valid non-prefixed constructor"
  | None -> err' ~loc "expected a constructor"

(** Declare the extension *)
let declare_target_ext' =
  List.map
    (fun (name, partial) ->
       declare_target' ~partial
       |> Extension.(declare_inline_with_path_arg name Context.signature_item)
            Ast_pattern.(pstr (pstr_eval (pexp_ident __') nil ^:: nil)))
    [("marshal.target", false); ("marshal.target.partial", true)]

(** Handle PPX arguments *)
let declare_encoder ~partial ~unsafe ~loc ~path:_ ~arg name str = match (partial, arg) with
  | true, None ->
      [pstr_extension ~loc (Location.error_extensionf ~loc "[%s] %s" "%%marshal.encoder.partial"
                                                           "expected an encoder argument") []]
  | false, Some _ ->
      [pstr_extension ~loc (Location.error_extensionf ~loc "[%s] %s" "%%marshal.encoder"
                                                           "does not expect any argument") []]
  | _ ->
      (* Mod => Mod : Gendarme.M with type t = E.t *)
      let mty = (pmty_with ~loc (mtid ~loc "Gendarme" "M") [Pwith_type (
        lident_t ~loc "t", ptyp_constr ~loc (ldot ~loc "E" "t") []
        |> tdecl ~loc ~name:(Loc.make ~loc "t"))
      ]) in

      let incl = match partial with
        | true ->
            let arg = Option.get arg in
            pmod_apply ~loc (ldot ~loc "E" "Make" |> pmod_ident ~loc) (pmod_ident ~loc:arg.loc arg)
            |> include_infos ~loc |> pstr_include ~loc
        | false ->
            (* include E *)
            include_ ~loc "E" in

      let aliases = match unsafe with
        | true -> []
        | false ->
            (* let marshal_safe = marshal *)
            alias ~loc "marshal_safe" "marshal"::

            (* let unmarshal_safe = unmarshal *)
            alias ~loc "unmarshal_safe" "unmarshal"::[] in

      (* Extend the module structure *)
      let str = pmod_structure ~loc:str.loc (incl::str.txt @ aliases) in

      [
        (* module rec Mod : Gendarme.M with type t = E.t = struct ... end *)
        pstr_recmodule ~loc [module_binding ~loc ~name:(Loc.make ~loc:name.loc (Some name.txt))
                                            ~expr:(pmod_constraint ~loc str mty)];

        (* include E *)
        include_ ~loc "E";

        (* include Mod *)
        include_ ~loc name.txt;
      ]

(** Declare module%marshal.encoder *)
let declare_encoder_ext =
  List.map
    (fun (name, partial, unsafe) ->
       let str pat =
         let expr = Ast_pattern.(pmod_structure __') in
         Ast_pattern.(pstr ((pat (module_binding ~name:(some __') ~expr)) ^:: nil)) in
       declare_encoder ~partial ~unsafe
       |> Extension.(declare_inline_with_path_arg name Context.structure_item)
            Ast_pattern.(alt (str pstr_module) (str (fun x -> pstr_recmodule (x ^:: nil)))))
    [("marshal.encoder", false, false); ("marshal.encoder.partial", true, true);
     ("marshal.encoder.unsafe", false, true)]

(** Build a generic marshaller match case *)
let build_generic_marshaller ty { pc_lhs; pc_guard; pc_rhs } (name, fs) =
  let loc = pc_lhs.ppat_loc in
  let pc_lhs = ppat_construct ~loc (lident_t ~loc name) None in
  let subst = object
    inherit Ast_traverse.map as super
    method! expression = function
      | { pexp_desc = Pexp_extension ({ txt; loc }, PStr []); _ } ->
          let e =
            pexp_apply ~loc (evar ~loc "get") [(Optional "v", evar ~loc txt); (Nolabel, ty)] in
          List.fold_left (fun acc f -> eapply ~loc (evar ~loc f) [acc]) e fs
      | e -> super#expression e
  end in
  { pc_lhs; pc_guard; pc_rhs = subst#expression pc_rhs }

(** Build a tuple marshaller match case *)
let build_tuple_marshaller ty { pc_lhs; pc_guard; pc_rhs } i =
  let n = i + 2 in
  let loc = pc_lhs.ppat_loc in
  let cstr = lident_t ~loc ("Tuple" ^ Int.to_string n) in
  let pat_vars = List.init n (fun i -> pvar ~loc ("%" ^ string_of_int i)) in
  let vpat_vars = List.init n (fun i -> pvar ~loc ("%" ^ string_of_int i ^ "'")) in
  let pc_lhs = ppat_construct ~loc cstr (Some (ppat_tuple ~loc pat_vars)) in
  let pat = ppat_tuple ~loc vpat_vars in
  let loc = pc_rhs.pexp_loc in
  let tuple =
    List.init n (fun i -> pexp_apply ~loc (evar ~loc "marshal")
      [(Labelled "v", evar ~loc ("%" ^ string_of_int i ^ "'"));
       (Nolabel, evar ~loc ("%" ^ string_of_int i))]) |> elist ~loc in
  let subst = object
    inherit Ast_traverse.map as super
    method! expression = function
      | { pexp_desc = Pexp_extension ({ txt; loc }, PStr []); _ } ->
          let expr =
            pexp_apply ~loc (evar ~loc "get") [(Optional "v", evar ~loc txt); (Nolabel, ty)] in
          pexp_let ~loc Nonrecursive [value_binding ~loc ~pat ~expr] tuple
      | e -> super#expression e
  end in
  { pc_lhs; pc_guard; pc_rhs = subst#expression pc_rhs }

(** Build a map marshaller match case *)
let build_map_marshaller ty { pc_lhs; pc_guard; pc_rhs } =
  let loc = pc_lhs.ppat_loc in
  let pat = ppat_tuple ~loc [pvar ~loc "%0"; pvar ~loc "%1"] in
  let vpat = ppat_tuple ~loc [pvar ~loc "%0'"; pvar ~loc "%1'"] in
  let pc_lhs = ppat_construct ~loc (lident_t ~loc "Map") (Some pat) in
  let loc = pc_rhs.pexp_loc in
  let lhs =
    List.fold_left (fun acc c -> ppat_or ~loc (ppat_construct ~loc (lident_t ~loc c) None) acc)
                   (ppat_construct ~loc (lident_t ~loc "Int") None)
                   ["Int32"; "Int64"; "Uint32"; "Uint64"; "Float"; "Float32"; "String"; "Bool"] in
  let v = ref "v" in
  let subst = object
    inherit Ast_traverse.map as super
    method! expression = function
      | { pexp_desc = Pexp_extension ({ txt; loc }, PStr []); _ } ->
          v := txt;
          eapply ~loc (evar ~loc "List.map") [
            pexp_fun ~loc Nolabel None vpat (pexp_tuple ~loc [
              eapply ~loc (evar ~loc "to_string") [evar ~loc "%0"; evar ~loc "%0'"];
              pexp_apply ~loc (evar ~loc "marshal") [
                (Labelled "v", evar ~loc "%1'"); (Nolabel, evar ~loc "%1")]]);
            pexp_apply ~loc (evar ~loc "get") [(Optional "v", evar ~loc txt); (Nolabel, ty)]]
      | e -> super#expression e
  end in
  let rhs = pexp_apply ~loc (evar ~loc "marshal") [
    (Optional "v", evar ~loc !v);
    (Nolabel, eapply ~loc (evar ~loc "list") [eapply ~loc (evar ~loc "pair") [evar ~loc "%0";
                                                                              evar ~loc "%1"]])] in
  let pc_rhs = pexp_match ~loc (eapply ~loc (evar ~loc "%0") [eunit ~loc])
    [case ~lhs ~guard:None ~rhs:(subst#expression pc_rhs);
     case ~lhs:(ppat_any ~loc) ~guard:None ~rhs] in
  { pc_lhs; pc_guard; pc_rhs }

(** Rewrite match%marshaller *)
let rewrite_marshaller ~loc ~path:_ ({ pexp_desc; _ } as e) =
  match pexp_desc with
  | Pexp_match (e', cases) ->
      let ty = pexp_fun ~loc Nolabel None (punit ~loc) e' in
      let rec rewrite_rec acc = function
        | { pc_lhs = { ppat_desc = Ppat_extension ({ txt = "int"; _ }, PStr []); _ }; _ }
          as hd::tl ->
            let cases = [("Int", []); ("Int32", ["Int32.to_int"]); ("Int64", ["Int64.to_int"]);
                         ("Uint32", ["Int32.unsigned_to_int"; "Cast.Option.get"]);
                         ("Uint64", ["Int64.unsigned_to_int"; "Cast.Option.get"])] in
            rewrite_rec (List.rev_append (List.map (build_generic_marshaller ty hd) cases) acc) tl
        | { pc_lhs = { ppat_desc = Ppat_extension ({ txt = "float"; _ }, PStr []); _ }; _ }
          as hd::tl ->
            let cases = [("Float", []); ("Float32", ["Int32.float_of_bits"])] in
            rewrite_rec (List.rev_append (List.map (build_generic_marshaller ty hd) cases) acc) tl
        | { pc_lhs = { ppat_desc = Ppat_extension ({ txt = "tuple"; _ }, PStr []); _ }; _ }
          as hd::tl ->
            rewrite_rec (List.rev_append (build_tuple_marshaller ty hd |> List.init 4) acc) tl
        | { pc_lhs = { ppat_desc = Ppat_extension ({ txt = "map"; _ }, PStr []); _ }; _ }
          as hd::tl -> rewrite_rec (build_map_marshaller ty hd::acc) tl
        | hd::tl -> rewrite_rec (hd::acc) tl
        | [] -> acc in
      let rhs =
        pexp_apply ~loc (evar ~loc "Gendarme.marshal")
          [(Nolabel, lident_t ~loc "M" |> pmod_ident ~loc |> pexp_pack ~loc);
           (Optional "v", evar ~loc "v"); (Nolabel, ty)] in
      let fallback = case ~lhs:(ppat_any ~loc) ~guard:None ~rhs in
      { e with pexp_desc = Pexp_match (e', fallback::rewrite_rec [] cases |> List.rev) }
  | _ -> Location.error_extensionf ~loc "%%marshaller can only be used on match expressions"
         |> pexp_extension ~loc

(** Declare match%marshaller *)
let declare_marshaller =
  Extension.(declare "marshaller" Context.expression) Ast_pattern.(single_expr_payload __)
    rewrite_marshaller

(** Build a generic unmarshaller match case *)
let build_generic_unmarshaller ~loc p { pc_guard; pc_rhs; _ } (name, fs) =
  let pc_lhs = ppat_tuple ~loc [ppat_construct ~loc (lident_t ~loc name) None; p] in
  let loc = pc_rhs.pexp_loc in
  let pc_rhs = List.fold_left (fun acc f -> eapply ~loc (evar ~loc f) [acc]) pc_rhs fs in
  { pc_lhs; pc_guard; pc_rhs }

(** Build a tuple unmarshaller match case *)
let build_tuple_unmarshaller ~loc p { pc_guard; pc_rhs; _ } i =
  let n = i + 2 in
  let cstr = lident_t ~loc ("Tuple" ^ Int.to_string n) in
  let pat_vars = List.init n (fun i -> pvar ~loc ("%" ^ string_of_int i)) in
  let vpat_vars = List.init n (fun i -> pvar ~loc ("%" ^ string_of_int i ^ "'")) in
  let pc_lhs = ppat_tuple ~loc [ppat_construct ~loc cstr (Some (ppat_tuple ~loc pat_vars)); p] in
  let subst = object
    inherit Ast_traverse.map as super
    method! pattern = function
      | { ppat_desc = Ppat_extension ({ loc; _ }, PStr []); _ } -> plist ~loc vpat_vars
      | p -> super#pattern p
  end in
  let loc = pc_rhs.pexp_loc in
  let pc_rhs =
    List.init n (fun i -> pexp_apply ~loc (evar ~loc "unmarshal")
      [(Labelled "v", evar ~loc ("%" ^ string_of_int i ^ "'"));
       (Nolabel, evar ~loc ("%" ^ string_of_int i))]) |> pexp_tuple ~loc in
  { pc_lhs = subst#pattern pc_lhs; pc_guard; pc_rhs }

(** Build a map unmarshaller match case *)
let build_map_unmarshaller ~loc p { pc_guard; pc_rhs; _ } =
  let pat = ppat_tuple ~loc [pvar ~loc "%0"; pvar ~loc "%1"] in
  let vpat = ppat_tuple ~loc [pvar ~loc "%0'"; pvar ~loc "%1'"] in
  let pc_lhs = ppat_tuple ~loc [ppat_construct ~loc (lident_t ~loc "Map") (Some pat); p] in
  let subst = object
    inherit Ast_traverse.map as super
    method! pattern = function
      | { ppat_desc = Ppat_extension ({ loc; _ }, PStr []); _ } -> pvar ~loc "%l"
      | p -> super#pattern p
  end in
  let loc = pc_rhs.pexp_loc in
  let lhs =
    List.fold_left (fun acc c -> ppat_or ~loc (ppat_construct ~loc (lident_t ~loc c) None) acc)
                   (ppat_construct ~loc (lident_t ~loc "Int") None)
                   ["Int32"; "Int64"; "Uint32"; "Uint64"; "Float"; "Float32"; "String"; "Bool"] in
  let rhs = eapply ~loc (evar ~loc "List.map") [
    pexp_fun ~loc Nolabel None vpat (pexp_tuple ~loc [
      eapply ~loc (evar ~loc "of_string") [evar ~loc "%0"; evar ~loc "%0'"];
      pexp_apply ~loc (evar ~loc "unmarshal") [(Labelled "v", evar ~loc "%1'");
                                               (Nolabel, evar ~loc "%1")]]);
    evar ~loc "%l"] in
  let pc_rhs = pexp_match ~loc (eapply ~loc (evar ~loc "%0") [eunit ~loc]) [
    case ~lhs ~guard:None ~rhs;
    case ~lhs:(ppat_any ~loc) ~guard:None ~rhs:(eapply ~loc (evar ~loc "raise")
         [pexp_construct ~loc (lident_t ~loc "Unimplemented_case") None])] in
  { pc_lhs = subst#pattern pc_lhs; pc_guard; pc_rhs }

(** Rewrite match%unmarshaller *)
let rewrite_unmarshaller ~loc ~path:_ ({ pexp_desc; _ } as e) =
  match pexp_desc with
  | Pexp_match ({ pexp_desc = Pexp_tuple (e'::e''::[]); _ } as tup, cases) ->
      let ty = pexp_fun ~loc Nolabel None (punit ~loc) e' in
      let rec rewrite_rec acc = function
        | { pc_lhs = { ppat_desc = Ppat_tuple [{ ppat_desc = Ppat_extension ({ txt = "int"; loc },
                                                                             PStr []); _ }; p]; _ };
            _ } as hd::tl ->
            let cases = [("Int", []); ("Int32", ["Int32.of_int"]); ("Int64", ["Int64.of_int"]);
                         ("Uint32", ["Int32.of_int"]); ("Uint64", ["Int64.of_int"])] in
            rewrite_rec
              (List.rev_append (List.map (build_generic_unmarshaller ~loc p hd) cases) acc) tl
        | { pc_lhs = { ppat_desc = Ppat_tuple [{ ppat_desc = Ppat_extension ({ txt = "float"; loc },
                                                                             PStr []); _ }; p]; _ };
            _ } as hd::tl ->
            let cases = [("Float", []); ("Float32", ["Int32.bits_of_float"])] in
            rewrite_rec
              (List.rev_append (List.map (build_generic_unmarshaller ~loc p hd) cases) acc) tl
        | { pc_lhs = { ppat_desc = Ppat_tuple [{ ppat_desc = Ppat_extension ({ txt = "tuple"; loc },
                                                                             PStr []); _ }; p]; _ };
            pc_rhs = { pexp_desc = Pexp_unreachable; _ }; _ } as hd::tl ->
            rewrite_rec (List.rev_append (build_tuple_unmarshaller ~loc p hd |> List.init 7) acc) tl
        | { pc_lhs = { ppat_desc = Ppat_tuple [{ ppat_desc = Ppat_extension ({ txt = "map"; loc },
                                                                             PStr []); _ }; p]; _ };
            pc_rhs = { pexp_desc = Pexp_unreachable; _ }; _ } as hd::tl ->
            rewrite_rec (build_map_unmarshaller ~loc p hd::acc) tl
        | hd::tl -> rewrite_rec (hd::acc) tl
        | [] -> acc in
      let rhs =
        pexp_apply ~loc (evar ~loc "Gendarme.unmarshal")
          [(Nolabel, lident_t ~loc "M" |> pmod_ident ~loc |> pexp_pack ~loc);
           (Optional "v", e''); (Nolabel, ty)] in
      let fallback = case ~lhs:(ppat_any ~loc) ~guard:None ~rhs in
      { e with pexp_desc = Pexp_match (tup, fallback::rewrite_rec [] cases |> List.rev) }
  | _ ->
      Location.error_extensionf ~loc "%%unmarshaller can only be used on binary match expressions"
      |> pexp_extension ~loc

(** Declare match%unmarshaller *)
let declare_unmarshaller =
  Extension.(declare "unmarshaller" Context.expression) Ast_pattern.(single_expr_payload __)
    rewrite_unmarshaller

(** Register the extension *)
let () =
  let extensions = declare_marshaller::declare_unmarshaller::declare_encoder_ext
                 @ declare_target_ext @ declare_target_ext' in
  Driver.register_transformation "ppx_marshal_ext" ~extensions
