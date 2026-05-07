open Ppxlib
module B = Ast_builder.Default

let pat_ui ~loc = B.ppat_var ~loc (Loc.make ~loc "[%ui]")
let expr_ui ~loc = B.pexp_ident ~loc (Loc.make ~loc (Lident "[%ui]"))

let ui =
  Context_free.Rule.extension
  @@ Extension.declare "ui" Extension.Context.expression
       Ast_pattern.(pstr nil)
       (fun ~loc ~path:_ ->
         let loc_string = Format.asprintf "%a" Location.print loc in
         [%expr
           Ui.update_loc [%e expr_ui ~loc]
             [%e Ast_builder.Default.(estring ~loc loc_string)]])

let traverse_ui =
  object
    inherit Ast_traverse.map as super

    method! expression e =
      let e = super#expression e in
      match e.pexp_desc with
      | Pexp_function
          ([ {
               pc_lhs = [%pat? [%ui]];
               pc_guard = None;
               pc_rhs = _body;
             } ] as cases) ->
          let loc = e.pexp_loc in
          let func =
            { e with pexp_desc = Pexp_function cases }
          in
          [%expr fun [%p pat_ui ~loc] -> 
            Ui.nest_loc [%e expr_ui ~loc] [%e func]]
      | _ -> e
  end

let traverse_ui_impl = traverse_ui#structure

let _ui_pat =
  Context_free.Rule.extension
  @@ Extension.declare "ui" Extension.Context.pattern
       Ast_pattern.(pstr nil)
       (fun ~loc ~path:_ -> [%pat? ui, loc])

let () =
  Driver.register_transformation "ui" ~rules:[ ui ] ~impl:traverse_ui_impl