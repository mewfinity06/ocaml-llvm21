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
