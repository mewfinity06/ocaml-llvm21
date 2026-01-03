open Base
open Stdio
module L = Llvm21.Llvm

let%expect_test "version_major_is_21" =
  let major, _, _ = L.get_version () in
  printf "%d\n" major;
  [%expect {|21|}]
;;

let%expect_test "build_add_function_ir" =
  let ctx = L.context_create () in
  let m = L.module_create "add" ctx in
  let i32 = L.i32_type ctx in
  let fn_ty = L.function_type ~params:[ i32; i32 ] ~return:i32 () in
  let fn = L.add_function m "add" fn_ty in
  let bb = L.append_basic_block ctx fn "entry" in
  let b = L.create_builder ctx in
  L.position_builder_at_end b bb;
  let a = L.get_param fn 0 in
  let c = L.get_param fn 1 in
  let sum = L.build_add b a c ~name:"sum" in
  ignore (L.build_ret b sum);
  (match L.verify_module m with
   | Ok () -> ()
   | Error msg -> failwith msg);
  printf "%s" (L.to_string m);
  L.dispose_builder b;
  L.dispose_module m;
  L.context_dispose ctx;
  [%expect
    {|
   ; ModuleID = 'add'
   source_filename = "add"

   define i32 @add(i32 %0, i32 %1) {
   entry:
     %sum = add i32 %0, %1
     ret i32 %sum
   }
   |}]
;;

let%expect_test "bitcode_roundtrip" =
  let ctx = L.context_create () in
  let m = L.module_create "round" ctx in
  let i32 = L.i32_type ctx in
  let fn_ty = L.function_type ~params:[ i32 ] ~return:i32 () in
  let fn = L.add_function m "id" fn_ty in
  let bb = L.append_basic_block ctx fn "entry" in
  let b = L.create_builder ctx in
  let p0 = L.get_param fn 0 in
  L.position_builder_at_end b bb;
  ignore (L.build_ret b p0);
  let buf = L.bitcode_write_to_memory_buffer m in
  let m2 = L.bitcode_parse_in_context ctx buf in
  (match L.verify_module m2 with
   | Ok () -> ()
   | Error msg -> failwith msg);
  printf "%s" (L.to_string m2);
  L.memory_buffer_dispose buf;
  L.dispose_builder b;
  L.dispose_module m2;
  L.dispose_module m;
  L.context_dispose ctx;
  [%expect
    {|
    source_filename = "round"

    define i32 @id(i32 %0) {
    entry:
      ret i32 %0
    }
    |}]
;;

let%expect_test "function_attributes_emit" =
  let ctx = L.context_create () in
  let m = L.module_create "attrs" ctx in
  let i32 = L.i32_type ctx in
  let fn_ty = L.function_type ~params:[ i32 ] ~return:i32 () in
  let fn = L.add_function m "f" fn_ty in
  let noinline_kind = L.get_enum_attribute_kind_for_name "noinline" in
  let attr = L.create_enum_attribute ctx ~kind_id:noinline_kind ~value:0L in
  L.add_function_attr fn attr;
  let buf = L.to_string m in
  printf "%s" buf;
  L.dispose_module m;
  L.context_dispose ctx;
  [%expect
    {|
    ; ModuleID = 'attrs'
    source_filename = "attrs"

    ; Function Attrs: noinline
    declare i32 @f(i32) #0

    attributes #0 = { noinline }
    |}]
;;

let%expect_test "debug_info_minimal" =
  let ctx = L.context_create () in
  let m = L.module_create "di" ctx in
  let dib = L.di_builder_create m in
  let file = L.di_file ~builder:dib ~filename:"di.c" ~directory:"/tmp" in
  let cu =
    L.di_compile_unit
      ~builder:dib
      ~lang:0x0004
      ~file
      ~producer:"ocaml"
      ~is_optimized:false
      ~flags:""
      ~runtime_ver:0
      ~split_name:""
      ~emission_kind:2
      ~dwo_id:0L
      ~split_debug_inlining:false
      ~debug_info_for_profiling:false
      ~sys_root:""
      ~sdk:""
  in
  ignore cu;
  let i32 = L.i32_type ctx in
  let fn_ty = L.function_type ~params:[ i32 ] ~return:i32 () in
  let fn = L.add_function m "g" fn_ty in
  let di_i32 =
    L.di_basic_type ~builder:dib ~name:"i32" ~size_in_bits:32L ~encoding:0x05 ()
  in
  let sub_ty = L.di_subroutine_type ~builder:dib ~file ~flags:0 [ di_i32 ] in
  let subp =
    L.di_function
      ~builder:dib
      ~scope:file
      ~name:"g"
      ~linkage_name:"g"
      ~file
      ~line:1
      ~type_:sub_ty
      ~scope_line:1
      ~flags:0
      ~is_local:false
      ~is_definition:true
      ~is_optimized:false
      ~function_value:fn
      ()
  in
  ignore subp;
  let bb = L.append_basic_block ctx fn "entry" in
  let b = L.create_builder ctx in
  let loc = L.di_debug_location ~ctx ~line:1 ~col:1 ~scope:subp () in
  L.set_current_debug_location b loc;
  let p0 = L.get_param fn 0 in
  L.position_builder_at_end b bb;
  ignore (L.build_ret b p0);
  L.di_builder_finalize dib;
  (match L.verify_module m with
   | Ok () -> ()
   | Error msg -> failwith msg);
  printf "%s" (L.to_string m);
  L.dispose_builder b;
  L.dispose_module m;
  L.context_dispose ctx;
  [%expect
    {|
    ; ModuleID = 'di'
    source_filename = "di"

    define i32 @g(i32 %0) !dbg !2 {
    entry:
      ret i32 %0, !dbg !6
    }

    !llvm.dbg.cu = !{!0}

    !0 = distinct !DICompileUnit(language: DW_LANG_Cobol74, file: !1, producer: "ocaml", isOptimized: false, runtimeVersion: 0, emissionKind: LineTablesOnly, splitDebugInlining: false)
    !1 = !DIFile(filename: "di.c", directory: "/tmp")
    !2 = distinct !DISubprogram(name: "g", linkageName: "g", scope: !1, file: !1, line: 1, type: !3, scopeLine: 1, spFlags: DISPFlagDefinition, unit: !0)
    !3 = !DISubroutineType(types: !4)
    !4 = !{!5}
    !5 = !DIBasicType(name: "i32", size: 32, encoding: DW_ATE_signed)
    !6 = !DILocation(line: 1, column: 1, scope: !2)
    |}]
;;
