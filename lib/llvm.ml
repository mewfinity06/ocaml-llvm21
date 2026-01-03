open Ctypes
open Unsigned

exception Llvm_error of string

module Lib = struct
  (* Try a handful of common SONAMEs for LLVM 21 on Linux. *)
  let candidates =
    [ "libLLVM-21.so"; "libLLVM.so.21"; "libLLVM-21"; "libLLVM"; "LLVM-21"; "LLVM" ]
  ;;

  let rec first_available = function
    | [] ->
      let tried = String.concat ", " candidates in
      raise
        (Llvm_error ("Could not dlopen any LLVM shared library (tried: " ^ tried ^ ")"))
    | name :: rest ->
      (match Dl.dlopen ~flags:[ Dl.RTLD_NOW; Dl.RTLD_GLOBAL ] ~filename:name with
       | handle -> handle
       | exception Dl.DL_error _ -> first_available rest)
  ;;

  let handle = lazy (first_available candidates)
  let foreign name typ = Foreign.foreign ~from:(Lazy.force handle) name typ
end

type context = unit ptr
type module_ = unit ptr
type builder = unit ptr
type value = unit ptr
type typ = unit ptr
type basic_block = unit ptr

let nonnull name ptr =
  if to_voidp ptr = Ctypes.null then raise (Llvm_error (name ^ " returned NULL")) else ptr
;;

module Raw = struct
  let get_version =
    Lib.foreign "LLVMGetVersion" (ptr int @-> ptr int @-> ptr int @-> returning void)
  ;;

  let context_create = Lib.foreign "LLVMContextCreate" (void @-> returning (ptr void))
  let context_dispose = Lib.foreign "LLVMContextDispose" (ptr void @-> returning void)

  let module_create =
    Lib.foreign
      "LLVMModuleCreateWithNameInContext"
      (string @-> ptr void @-> returning (ptr void))
  ;;

  let dispose_module = Lib.foreign "LLVMDisposeModule" (ptr void @-> returning void)
  let int32_type = Lib.foreign "LLVMInt32TypeInContext" (ptr void @-> returning (ptr void))

  let function_type =
    Lib.foreign
      "LLVMFunctionType"
      (ptr void @-> ptr (ptr void) @-> uint32_t @-> int @-> returning (ptr void))
  ;;

  let const_int =
    Lib.foreign "LLVMConstInt" (ptr void @-> uint64_t @-> int @-> returning (ptr void))
  ;;

  let add_function =
    Lib.foreign
      "LLVMAddFunction"
      (ptr void @-> string @-> ptr void @-> returning (ptr void))
  ;;

  let append_basic_block =
    Lib.foreign
      "LLVMAppendBasicBlockInContext"
      (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let create_builder =
    Lib.foreign "LLVMCreateBuilderInContext" (ptr void @-> returning (ptr void))
  ;;

  let position_builder_at_end =
    Lib.foreign "LLVMPositionBuilderAtEnd" (ptr void @-> ptr void @-> returning void)
  ;;

  let build_add =
    Lib.foreign
      "LLVMBuildAdd"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_ret =
    Lib.foreign "LLVMBuildRet" (ptr void @-> ptr void @-> returning (ptr void))
  ;;

  let build_ret_void = Lib.foreign "LLVMBuildRetVoid" (ptr void @-> returning (ptr void))
  let dispose_builder = Lib.foreign "LLVMDisposeBuilder" (ptr void @-> returning void)

  let verify_module =
    Lib.foreign "LLVMVerifyModule" (ptr void @-> int @-> ptr (ptr char) @-> returning int)
  ;;

  let dispose_message = Lib.foreign "LLVMDisposeMessage" (ptr char @-> returning void)

  let print_module_to_string =
    Lib.foreign "LLVMPrintModuleToString" (ptr void @-> returning (ptr char))
  ;;

  let get_param =
    Lib.foreign "LLVMGetParam" (ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let build_call2 =
    Lib.foreign
      "LLVMBuildCall2"
      (ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr (ptr void)
       @-> uint32_t
       @-> string
       @-> returning (ptr void))
  ;;
end

let get_version () =
  let major = allocate int 0 in
  let minor = allocate int 0 in
  let patch = allocate int 0 in
  Raw.get_version major minor patch;
  !@major, !@minor, !@patch
;;

let require_major ?(expected = 21) () =
  let major, _, _ = get_version () in
  if major <> expected
  then
    raise
      (Llvm_error
         (Printf.sprintf "LLVM major version %d found, but %d required" major expected))
;;

let context_create () = Raw.context_create () |> nonnull "LLVMContextCreate"
let context_dispose = Raw.context_dispose

let module_create name ctx =
  Raw.module_create name ctx |> nonnull "LLVMModuleCreateWithNameInContext"
;;

let dispose_module = Raw.dispose_module
let i32_type ctx = Raw.int32_type ctx |> nonnull "LLVMInt32TypeInContext"

let function_type ?(params = []) ~return ?(is_var_arg = false) () =
  let params_array = CArray.of_list (ptr void) params in
  let param_count = UInt32.of_int (List.length params) in
  Raw.function_type
    return
    (CArray.start params_array)
    param_count
    (if is_var_arg then 1 else 0)
  |> nonnull "LLVMFunctionType"
;;

let const_int ?(signed = false) typ value =
  Raw.const_int typ (UInt64.of_int value) (if signed then 1 else 0)
  |> nonnull "LLVMConstInt"
;;

let add_function modl name func_ty =
  Raw.add_function modl name func_ty |> nonnull "LLVMAddFunction"
;;

let append_basic_block ctx fn name =
  Raw.append_basic_block ctx fn name |> nonnull "LLVMAppendBasicBlockInContext"
;;

let create_builder ctx = Raw.create_builder ctx |> nonnull "LLVMCreateBuilderInContext"
let position_builder_at_end = Raw.position_builder_at_end

let build_add ?(name = "") builder lhs rhs =
  Raw.build_add builder lhs rhs name |> nonnull "LLVMBuildAdd"
;;

let build_ret builder v = Raw.build_ret builder v |> nonnull "LLVMBuildRet"
let build_ret_void builder = Raw.build_ret_void builder |> nonnull "LLVMBuildRetVoid"
let dispose_builder = Raw.dispose_builder
let get_param fn idx = Raw.get_param fn (UInt32.of_int idx) |> nonnull "LLVMGetParam"

let build_call ?(name = "") builder func_ty callee args =
  let args_array = CArray.of_list (ptr void) args in
  let arg_count = UInt32.of_int (List.length args) in
  Raw.build_call2 builder func_ty callee (CArray.start args_array) arg_count name
  |> nonnull "LLVMBuildCall2"
;;

let to_string modl =
  let raw = Raw.print_module_to_string modl in
  if to_voidp raw = Ctypes.null
  then ""
  else (
    let text = coerce (ptr char) string raw in
    Raw.dispose_message raw;
    text)
;;

let verify_module modl =
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let action_return_status =
    2
    (* LLVMReturnStatusAction in the C API. *)
  in
  let status = Raw.verify_module modl action_return_status msg in
  if status = 0
  then Ok ()
  else (
    let raw = !@msg in
    let message =
      if to_voidp raw = Ctypes.null
      then "LLVMVerifyModule returned non-zero"
      else (
        let text = coerce (ptr char) string raw in
        Raw.dispose_message raw;
        text)
    in
    Error message)
;;
