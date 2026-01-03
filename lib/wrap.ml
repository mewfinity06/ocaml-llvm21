open Ctypes
open Unsigned
open Support
module R = Raw

type context = R.context
type module_ = R.module_
type builder = R.builder
type value = R.value
type typ = R.typ
type basic_block = R.basic_block
type pass_manager = R.pass_manager
type memory_buffer = R.memory_buffer
type target = R.target
type target_machine = R.target_machine
type target_data = R.target_data
type execution_engine = R.execution_engine
type pass_manager_builder = R.pass_manager_builder
type attribute = R.attribute
type metadata = R.metadata
type object_file = R.object_file
type section_iterator = R.section_iterator
type orc_lljit = R.orc_lljit
type orc_jit_dylib = R.orc_jit_dylib
type orc_thread_safe_module = R.orc_thread_safe_module
type orc_thread_safe_context = R.orc_thread_safe_context
type di_builder = R.di_builder

let get_version () =
  let major = allocate int 0 in
  let minor = allocate int 0 in
  let patch = allocate int 0 in
  R.Core.get_version major minor patch;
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

let context_create () = R.Core.context_create () |> nonnull "LLVMContextCreate"
let context_dispose = R.Core.context_dispose

let module_create name ctx =
  R.Core.module_create name ctx |> nonnull "LLVMModuleCreateWithNameInContext"
;;

let dispose_module = R.Core.dispose_module
let set_data_layout m dl = R.Core.set_data_layout m dl
let set_target m tgt = R.Core.set_target m tgt

(* Types *)
let void_type ctx = R.Core.void_type ctx |> nonnull "LLVMVoidTypeInContext"
let label_type ctx = R.Core.label_type ctx |> nonnull "LLVMLabelTypeInContext"
let i1_type ctx = R.Core.int1_type ctx |> nonnull "LLVMInt1TypeInContext"
let i8_type ctx = R.Core.int8_type ctx |> nonnull "LLVMInt8TypeInContext"
let i16_type ctx = R.Core.int16_type ctx |> nonnull "LLVMInt16TypeInContext"
let i32_type ctx = R.Core.int32_type ctx |> nonnull "LLVMInt32TypeInContext"
let i64_type ctx = R.Core.int64_type ctx |> nonnull "LLVMInt64TypeInContext"
let i128_type ctx = R.Core.int128_type ctx |> nonnull "LLVMInt128TypeInContext"
let float_type ctx = R.Core.float_type ctx |> nonnull "LLVMFloatTypeInContext"
let double_type ctx = R.Core.double_type ctx |> nonnull "LLVMDoubleTypeInContext"

let pointer_type ~addrspace t =
  R.Core.pointer_type t (UInt32.of_int addrspace) |> nonnull "LLVMPointerType"
;;

let struct_type ?(packed = false) ctx elts =
  let arr = CArray.of_list (ptr void) elts in
  let count = UInt32.of_int (List.length elts) in
  R.Core.struct_type ctx (CArray.start arr) count (if packed then 1 else 0)
  |> nonnull "LLVMStructTypeInContext"
;;

let array_type t len = R.Core.array_type t (UInt32.of_int len) |> nonnull "LLVMArrayType"

let function_type ?(params = []) ~return ?(is_var_arg = false) () =
  let params_array = CArray.of_list (ptr void) params in
  let param_count = UInt32.of_int (List.length params) in
  R.Core.function_type
    return
    (CArray.start params_array)
    param_count
    (if is_var_arg then 1 else 0)
  |> nonnull "LLVMFunctionType"
;;

(* Constants *)
let const_int ?(signed = false) typ value =
  R.Core.const_int typ (UInt64.of_int64 value) (if signed then 1 else 0)
  |> nonnull "LLVMConstInt"
;;

let const_int32 ?(signed = false) typ value = const_int ~signed typ (Int64.of_int value)
let const_null ty = R.Core.const_null ty |> nonnull "LLVMConstNull"
let const_pointer_null ty = R.Core.const_pointer_null ty |> nonnull "LLVMConstPointerNull"

let const_string ?(null_terminated = false) ctx s =
  R.Core.const_string
    ctx
    s
    (UInt32.of_int (String.length s))
    (if null_terminated then 0 else 1)
  |> nonnull "LLVMConstStringInContext"
;;

let const_struct ?(packed = false) ctx elts =
  let arr = CArray.of_list (ptr void) elts in
  let count = UInt32.of_int (List.length elts) in
  R.Core.const_struct ctx (CArray.start arr) count (if packed then 1 else 0)
  |> nonnull "LLVMConstStructInContext"
;;

let const_array ty elts =
  let arr = CArray.of_list (ptr void) elts in
  let count = UInt32.of_int (List.length elts) in
  R.Core.const_array ty (CArray.start arr) count |> nonnull "LLVMConstArray"
;;

(* Globals and functions *)
let add_function m name ty = R.Core.add_function m name ty |> nonnull "LLVMAddFunction"
let add_global m ty name = R.Core.add_global m ty name |> nonnull "LLVMAddGlobal"
let set_initializer g v = R.Core.set_initializer g v

(* Basic blocks *)
let append_basic_block ctx fn name =
  R.Core.append_basic_block ctx fn name |> nonnull "LLVMAppendBasicBlockInContext"
;;

let insert_basic_block ctx before name =
  R.Core.insert_basic_block ctx before name |> nonnull "LLVMInsertBasicBlockInContext"
;;

(* Builder *)
let create_builder ctx = R.Core.create_builder ctx |> nonnull "LLVMCreateBuilderInContext"
let dispose_builder = R.Core.dispose_builder
let position_builder_at_end = R.Core.position_builder_at_end

let build_add ?(name = "") b lhs rhs =
  R.Core.build_add b lhs rhs name |> nonnull "LLVMBuildAdd"
;;

let build_sub ?(name = "") b lhs rhs =
  R.Core.build_sub b lhs rhs name |> nonnull "LLVMBuildSub"
;;

let build_mul ?(name = "") b lhs rhs =
  R.Core.build_mul b lhs rhs name |> nonnull "LLVMBuildMul"
;;

let build_udiv ?(name = "") b lhs rhs =
  R.Core.build_udiv b lhs rhs name |> nonnull "LLVMBuildUDiv"
;;

let build_sdiv ?(name = "") b lhs rhs =
  R.Core.build_sdiv b lhs rhs name |> nonnull "LLVMBuildSDiv"
;;

let build_urem ?(name = "") b lhs rhs =
  R.Core.build_urem b lhs rhs name |> nonnull "LLVMBuildURem"
;;

let build_srem ?(name = "") b lhs rhs =
  R.Core.build_srem b lhs rhs name |> nonnull "LLVMBuildSRem"
;;

let build_fadd ?(name = "") b lhs rhs =
  R.Core.build_fadd b lhs rhs name |> nonnull "LLVMBuildFAdd"
;;

let build_fsub ?(name = "") b lhs rhs =
  R.Core.build_fsub b lhs rhs name |> nonnull "LLVMBuildFSub"
;;

let build_fmul ?(name = "") b lhs rhs =
  R.Core.build_fmul b lhs rhs name |> nonnull "LLVMBuildFMul"
;;

let build_fdiv ?(name = "") b lhs rhs =
  R.Core.build_fdiv b lhs rhs name |> nonnull "LLVMBuildFDiv"
;;

let build_neg ?(name = "") b v = R.Core.build_neg b v name |> nonnull "LLVMBuildNeg"
let build_not ?(name = "") b v = R.Core.build_not b v name |> nonnull "LLVMBuildNot"

let build_icmp ?(name = "") pred b lhs rhs =
  R.Core.build_icmp b pred lhs rhs name |> nonnull "LLVMBuildICmp"
;;

let build_fcmp ?(name = "") pred b lhs rhs =
  R.Core.build_fcmp b pred lhs rhs name |> nonnull "LLVMBuildFCmp"
;;

let build_select ?(name = "") b c t f =
  R.Core.build_select b c t f name |> nonnull "LLVMBuildSelect"
;;

let build_load ?(name = "") ~ty b ptr =
  R.Core.build_load2 b ty ptr name |> nonnull "LLVMBuildLoad2"
;;

let build_store b v ptr = R.Core.build_store b v ptr |> nonnull "LLVMBuildStore"

let build_gep ?(name = "") ~result_ty b base_ptr indices =
  let arr = CArray.of_list (ptr void) indices in
  let count = UInt32.of_int (List.length indices) in
  R.Core.build_gep2 b result_ty base_ptr (CArray.start arr) count name
  |> nonnull "LLVMBuildGEP2"
;;

let build_bitcast ?(name = "") b v ty =
  R.Core.build_bitcast b v ty name |> nonnull "LLVMBuildBitCast"
;;

let build_call ?(name = "") b func_ty callee args =
  let arr = CArray.of_list (ptr void) args in
  let count = UInt32.of_int (List.length args) in
  R.Core.build_call2 b func_ty callee (CArray.start arr) count name
  |> nonnull "LLVMBuildCall2"
;;

let build_phi ?(name = "") b ty = R.Core.build_phi b ty name |> nonnull "LLVMBuildPhi"

let add_incoming phi values blocks =
  let vals = CArray.of_list (ptr void) values in
  let blks = CArray.of_list (ptr void) blocks in
  let count = UInt32.of_int (List.length values) in
  R.Core.add_incoming phi (CArray.start vals) (CArray.start blks) count
;;

let build_ret b v = R.Core.build_ret b v |> nonnull "LLVMBuildRet"
let build_ret_void b = R.Core.build_ret_void b |> nonnull "LLVMBuildRetVoid"
let build_br b dest = R.Core.build_br b dest |> nonnull "LLVMBuildBr"

let build_cond_br b cond t f =
  R.Core.build_cond_br b cond t f |> nonnull "LLVMBuildCondBr"
;;

(* Accessors *)
let get_param fn idx = R.Core.get_param fn (UInt32.of_int idx) |> nonnull "LLVMGetParam"

let get_named_function m name =
  R.Core.get_named_function m name |> nonnull "LLVMGetNamedFunction"
;;

let get_insert_block b = R.Core.get_insert_block b |> nonnull "LLVMGetInsertBlock"
let set_subprogram fn subp = R.Core.set_subprogram fn subp
let set_current_debug_location builder loc = R.Core.set_current_debug_location builder loc
let value_as_metadata v = R.Core.value_as_metadata v |> nonnull "LLVMValueAsMetadata"

let metadata_as_value ctx md =
  R.Core.metadata_as_value ctx md |> nonnull "LLVMMetadataAsValue"
;;

(* Printing and verification *)
let to_string m =
  let raw = R.Printing.print_module_to_string m in
  if to_voidp raw = Ctypes.null
  then ""
  else (
    let text = coerce (ptr char) string raw in
    R.Printing.dispose_message raw;
    text)
;;

let verify_module m =
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let action_return_status = 2 in
  let status = R.Analysis.verify_module m action_return_status msg in
  if status = 0
  then Ok ()
  else (
    let raw = !@msg in
    let message =
      if to_voidp raw = Ctypes.null
      then "LLVMVerifyModule returned non-zero"
      else (
        let text = coerce (ptr char) string raw in
        R.Printing.dispose_message raw;
        text)
    in
    Error message)
;;

(* Pass manager *)
let pass_manager_create () = R.PassManager.create () |> nonnull "LLVMCreatePassManager"
let pass_manager_run pm m = R.PassManager.run pm m = 1
let pass_manager_dispose = R.PassManager.dispose

(* Pass manager builder *)
let pass_manager_builder_create () =
  R.PassManagerBuilder.create () |> nonnull "LLVMPassManagerBuilderCreate"
;;

let pass_manager_builder_set_opt_level b lvl =
  R.PassManagerBuilder.set_opt_level b (UInt32.of_int lvl)
;;

let pass_manager_builder_set_size_level b lvl =
  R.PassManagerBuilder.set_size_level b (UInt32.of_int lvl)
;;

let pass_manager_builder_set_disable_unroll_loops b flag =
  R.PassManagerBuilder.set_disable_unroll_loops b (if flag then 1 else 0)
;;

let pass_manager_builder_set_disable_simplify_lib_calls b flag =
  R.PassManagerBuilder.set_disable_simplify_lib_calls b (if flag then 1 else 0)
;;

let pass_manager_builder_use_inliner_with_threshold b threshold =
  R.PassManagerBuilder.use_inliner_with_threshold b (UInt32.of_int threshold)
;;

let pass_manager_builder_populate_module_pass_manager b pm =
  R.PassManagerBuilder.populate_module_pass_manager b pm
;;

let pass_manager_builder_populate_function_pass_manager b pm =
  R.PassManagerBuilder.populate_function_pass_manager b pm
;;

let pass_manager_builder_dispose = R.PassManagerBuilder.dispose

(* Attributes *)
let create_enum_attribute ctx ~kind_id ~value =
  R.Attributes.create_enum_attribute ctx (UInt32.of_int kind_id) (UInt64.of_int64 value)
  |> nonnull "LLVMCreateEnumAttribute"
;;

let create_string_attribute ctx ~key ~value =
  R.Attributes.create_string_attribute
    ctx
    key
    (UInt32.of_int (String.length key))
    value
    (UInt32.of_int (String.length value))
  |> nonnull "LLVMCreateStringAttribute"
;;

let get_enum_attribute_kind_for_name name =
  R.Attributes.get_enum_attribute_kind_for_name name (Size_t.of_int (String.length name))
  |> UInt32.to_int
;;

let get_last_enum_attribute_kind () =
  R.Attributes.get_last_enum_attribute_kind () |> UInt32.to_int
;;

let get_enum_attribute_value attr =
  R.Attributes.get_enum_attribute_value attr |> UInt64.to_int64
;;

let get_string_attribute_value attr =
  let len = allocate size_t (Size_t.of_int 0) in
  let raw = R.Attributes.get_string_attribute_value attr len in
  if to_voidp raw = Ctypes.null
  then ""
  else string_from_ptr raw ~length:(Size_t.to_int !@len)
;;

let add_attribute_at_index fn idx attr =
  R.Attributes.add_attribute_at_index fn (UInt32.of_int idx) attr
;;

let attribute_index_function = UInt32.max_int
let attribute_index_return = UInt32.zero

let add_function_attr fn attr =
  R.Attributes.add_attribute_at_index fn attribute_index_function attr
;;

let add_return_attr fn attr =
  R.Attributes.add_attribute_at_index fn attribute_index_return attr
;;

let add_param_attr fn idx attr =
  (* Parameter attribute indexes are 1-based in LLVMAttributeIndex. *)
  let idx' = idx + 1 in
  R.Attributes.add_attribute_at_index fn (UInt32.of_int idx') attr
;;

let get_attributes_at_index fn idx =
  let count =
    R.Attributes.get_attribute_count_at_index fn (UInt32.of_int idx) |> UInt32.to_int
  in
  if count = 0
  then []
  else (
    let arr = CArray.make (ptr void) count in
    R.Attributes.get_attributes_at_index fn (UInt32.of_int idx) (CArray.start arr);
    List.init count (fun i -> CArray.get arr i))
;;

let remove_enum_attribute_at_index fn idx kind_id =
  R.Attributes.remove_enum_attribute_at_index
    fn
    (UInt32.of_int idx)
    (UInt32.of_int kind_id)
;;

let remove_string_attribute_at_index fn idx key =
  R.Attributes.remove_string_attribute_at_index
    fn
    (UInt32.of_int idx)
    key
    (UInt32.of_int (String.length key))
;;

(* Metadata *)
let md_string ctx s =
  R.Metadata.md_string_in_context ctx s (UInt32.of_int (String.length s))
  |> nonnull "LLVMMDStringInContext"
;;

let md_node ctx nodes =
  let arr = CArray.of_list (ptr void) nodes in
  let count = UInt32.of_int (List.length nodes) in
  R.Metadata.md_node_in_context ctx (CArray.start arr) count
  |> nonnull "LLVMMDNodeInContext"
;;

let md_kind_id ctx name =
  R.Metadata.get_md_kind_id_in_context ctx name (UInt32.of_int (String.length name))
  |> UInt32.to_int
;;

let set_metadata inst kind_id node =
  R.Metadata.set_metadata inst (UInt32.of_int kind_id) node
;;

let add_named_metadata_operand m name node =
  R.Metadata.add_named_metadata_operand m name node
;;

let get_named_metadata_operands m name =
  let count = R.Metadata.get_named_metadata_num_operands m name |> UInt32.to_int in
  if count = 0
  then []
  else (
    let arr = CArray.make (ptr void) count in
    R.Metadata.get_named_metadata_operands m name (CArray.start arr);
    List.init count (fun i -> CArray.get arr i))
;;

(* DIBuilder / Debug Info *)
let di_builder_create m = R.DIB.create m |> nonnull "LLVMDIBuilderCreate"
let di_builder_dispose = R.DIB.dispose
let di_builder_finalize = R.DIB.finalize

let di_file ~builder ~filename ~directory =
  R.DIB.create_file
    builder
    filename
    (Size_t.of_int (String.length filename))
    directory
    (Size_t.of_int (String.length directory))
  |> nonnull "LLVMDIBuilderCreateFile"
;;

let di_compile_unit
      ~builder
      ~lang
      ~file
      ~producer
      ~is_optimized
      ~flags
      ~runtime_ver
      ~split_name
      ~emission_kind
      ~dwo_id
      ~split_debug_inlining
      ~debug_info_for_profiling
      ~sys_root
      ~sdk
  =
  R.DIB.create_compile_unit
    builder
    (UInt32.of_int lang)
    file
    producer
    (Size_t.of_int (String.length producer))
    (if is_optimized then 1 else 0)
    flags
    (Size_t.of_int (String.length flags))
    (UInt32.of_int runtime_ver)
    split_name
    (Size_t.of_int (String.length split_name))
    (UInt32.of_int emission_kind)
    (UInt64.of_int64 dwo_id)
    (if split_debug_inlining then 1 else 0)
    (if debug_info_for_profiling then 1 else 0)
    sys_root
    (Size_t.of_int (String.length sys_root))
    sdk
    (Size_t.of_int (String.length sdk))
  |> nonnull "LLVMDIBuilderCreateCompileUnit"
;;

let di_subroutine_type ~builder ~file ?(flags = 0) params =
  let arr = CArray.of_list (ptr void) params in
  R.DIB.create_subroutine_type
    builder
    file
    (CArray.start arr)
    (UInt32.of_int (List.length params))
    (UInt32.of_int flags)
  |> nonnull "LLVMDIBuilderCreateSubroutineType"
;;

let di_basic_type ~builder ~name ~size_in_bits ~encoding ?(flags = 0) () =
  R.DIB.create_basic_type
    builder
    name
    (Size_t.of_int (String.length name))
    (UInt64.of_int64 size_in_bits)
    (UInt32.of_int encoding)
    (UInt32.of_int flags)
  |> nonnull "LLVMDIBuilderCreateBasicType"
;;

let di_pointer_type ~builder ~pointee ~size_in_bits ~align_in_bits ~addrspace ~name =
  R.DIB.create_pointer_type
    builder
    pointee
    (UInt64.of_int64 size_in_bits)
    (UInt64.of_int64 align_in_bits)
    (UInt32.of_int addrspace)
    name
    (Size_t.of_int (String.length name))
  |> nonnull "LLVMDIBuilderCreatePointerType"
;;

let di_typedef ~builder ~type_ ~name ~file ~line ~scope ~align_in_bits ~flags =
  R.DIB.create_typedef
    builder
    type_
    name
    (Size_t.of_int (String.length name))
    file
    (UInt32.of_int line)
    scope
    (UInt32.of_int align_in_bits)
    (UInt32.of_int flags)
  |> nonnull "LLVMDIBuilderCreateTypedef"
;;

let di_namespace ~builder ~scope ~name ~export_symbols =
  R.DIB.create_namespace
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    (if export_symbols then 1 else 0)
  |> nonnull "LLVMDIBuilderCreateNameSpace"
;;

let di_lexical_block_file ~builder ~scope ~file ~discriminator =
  R.DIB.create_lexical_block_file builder scope file (UInt32.of_int discriminator)
  |> nonnull "LLVMDIBuilderCreateLexicalBlockFile"
;;

let di_type_array ~builder elements =
  let arr = CArray.of_list (ptr void) elements in
  R.DIB.get_or_create_type_array
    builder
    (coerce (ptr (ptr void)) (ptr void) (CArray.start arr))
    (UInt32.of_int (List.length elements))
  |> nonnull "LLVMDIBuilderGetOrCreateTypeArray"
;;

let di_array ~builder elements =
  let arr = CArray.of_list (ptr void) elements in
  R.DIB.get_or_create_array
    builder
    (coerce (ptr (ptr void)) (ptr void) (CArray.start arr))
    (UInt32.of_int (List.length elements))
  |> nonnull "LLVMDIBuilderGetOrCreateArray"
;;

let di_array_type ~builder ~size_in_bits ~align_in_bits ~elem_type ~subscripts =
  let subs_arr = di_array ~builder subscripts in
  R.DIB.create_array_type
    builder
    (UInt64.of_int64 size_in_bits)
    (UInt32.of_int align_in_bits)
    elem_type
    subs_arr
    (UInt32.of_int (List.length subscripts))
  |> nonnull "LLVMDIBuilderCreateArrayType"
;;

let di_member_type
      ~builder
      ~scope
      ~name
      ~file
      ~line
      ~size_in_bits
      ~align_in_bits
      ~offset_in_bits
      ~flags
      ~type_
  =
  R.DIB.create_member_type
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    file
    (UInt32.of_int line)
    (UInt64.of_int64 size_in_bits)
    (UInt64.of_int64 align_in_bits)
    (UInt32.of_int offset_in_bits)
    type_
    (UInt32.of_int flags)
  |> nonnull "LLVMDIBuilderCreateMemberType"
;;

let di_struct_type
      ~builder
      ~scope
      ~name
      ~file
      ~line
      ~size_in_bits
      ~align_in_bits
      ~flags
      ~elements
      ~derived_from
      ~vtable_holder
      ~unique_id
  =
  let elems = CArray.of_list (ptr void) elements in
  R.DIB.create_struct_type
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    file
    (UInt64.of_int64 line)
    (UInt64.of_int64 size_in_bits)
    (UInt32.of_int align_in_bits)
    (UInt32.of_int flags)
    derived_from
    (coerce (ptr (ptr void)) (ptr void) (CArray.start elems))
    (UInt32.of_int (List.length elements))
    (UInt32.of_int 0)
    vtable_holder
    unique_id
    (Size_t.of_int (String.length unique_id))
  |> nonnull "LLVMDIBuilderCreateStructType"
;;

let di_class_type
      ~builder
      ~scope
      ~name
      ~file
      ~line
      ~size_in_bits
      ~align_in_bits
      ~offset_in_bits
      ~elements
      ~derived_from
      ~vtable_holder
      ~template_params
      ~identifier
  =
  let elems = CArray.of_list (ptr void) elements in
  R.DIB.create_class_type
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    file
    (UInt32.of_int line)
    (UInt64.of_int64 size_in_bits)
    (UInt64.of_int64 align_in_bits)
    (UInt32.of_int offset_in_bits)
    derived_from
    (coerce (ptr (ptr void)) (ptr void) (CArray.start elems))
    (UInt32.of_int (List.length elements))
    vtable_holder
    template_params
    (from_voidp void Ctypes.null)
    identifier
    (Size_t.of_int (String.length identifier))
  |> nonnull "LLVMDIBuilderCreateClassType"
;;

let di_union_type
      ~builder
      ~scope
      ~name
      ~file
      ~line
      ~size_in_bits
      ~align_in_bits
      ~flags
      ~elements
      ~identifier
  =
  let elems_arr = CArray.of_list (ptr void) elements in
  let elems =
    R.DIB.get_or_create_array
      builder
      (coerce (ptr (ptr void)) (ptr void) (CArray.start elems_arr))
      (UInt32.of_int (List.length elements))
  in
  R.DIB.create_union_type
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    file
    (UInt32.of_int line)
    (UInt64.of_int64 size_in_bits)
    (UInt32.of_int align_in_bits)
    (UInt32.of_int flags)
    elems
    (UInt32.of_int 0)
    identifier
    (Size_t.of_int (String.length identifier))
  |> nonnull "LLVMDIBuilderCreateUnionType"
;;

let di_constant_value_expression ~builder ~value =
  R.DIB.create_constant_value_expression builder value
  |> nonnull "LLVMDIBuilderCreateConstantValueExpression"
;;

let di_expression_fragment ~builder ~expr ~offset_in_bits ~size_in_bits =
  R.DIB.create_expression_fragment
    builder
    expr
    (UInt32.of_int offset_in_bits)
    (UInt32.of_int size_in_bits)
  |> nonnull "LLVMDIBuilderCreateExpressionFragment"
;;

let di_function
      ~builder
      ~scope
      ~name
      ~linkage_name
      ~file
      ~line
      ~type_
      ~scope_line
      ~flags
      ~is_local
      ~is_definition
      ~is_optimized
      ~function_value
      ?function_decl
      ?type_params
      ?decl_align
      ()
  =
  let opt md = Option.value md ~default:(from_voidp void Ctypes.null) in
  R.DIB.create_function
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    linkage_name
    (Size_t.of_int (String.length linkage_name))
    file
    (UInt32.of_int line)
    type_
    (if is_local then 1 else 0)
    (if is_definition then 1 else 0)
    (UInt32.of_int scope_line)
    (UInt32.of_int flags)
    (if is_optimized then 1 else 0)
    (opt function_decl)
    (opt type_params)
    (opt decl_align)
  |> nonnull "LLVMDIBuilderCreateFunction"
  |> fun subp ->
  set_subprogram function_value subp;
  subp
;;

let di_lexical_block ~builder ~scope ~file ~line ~col =
  R.DIB.create_lexical_block builder scope file (UInt32.of_int line) (UInt32.of_int col)
  |> nonnull "LLVMDIBuilderCreateLexicalBlock"
;;

let di_debug_location ~ctx ~line ~col ~scope ?inlined_at () =
  R.DIB.create_debug_location
    ctx
    (UInt32.of_int line)
    (UInt32.of_int col)
    scope
    (Option.value inlined_at ~default:(from_voidp void Ctypes.null))
  |> nonnull "LLVMDIBuilderCreateDebugLocation"
;;

let di_auto_variable
      ~builder
      ~scope
      ~name
      ~file
      ~line
      ~type_
      ~always_preserve
      ~flags
      ~align_in_bits
  =
  R.DIB.create_auto_variable
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    file
    (UInt32.of_int line)
    type_
    (if always_preserve then 1 else 0)
    (UInt32.of_int flags)
    (UInt32.of_int align_in_bits)
  |> nonnull "LLVMDIBuilderCreateAutoVariable"
;;

let di_parameter_variable
      ~builder
      ~scope
      ~name
      ~arg_no
      ~file
      ~line
      ~type_
      ~always_preserve
      ~flags
  =
  R.DIB.create_parameter_variable
    builder
    scope
    name
    (Size_t.of_int (String.length name))
    (UInt32.of_int arg_no)
    file
    (UInt32.of_int line)
    type_
    (if always_preserve then 1 else 0)
    (UInt32.of_int flags)
  |> nonnull "LLVMDIBuilderCreateParameterVariable"
;;

let di_expression ?(elements = []) builder =
  let arr = CArray.of_list int64_t elements in
  R.DIB.create_expression
    builder
    (CArray.start arr)
    (Size_t.of_int (List.length elements))
  |> nonnull "LLVMDIBuilderCreateExpression"
;;

let di_insert_declare_at_end ~builder ~storage ~var_info ~expr ~debug_loc ~at_end =
  R.DIB.insert_declare_at_end builder storage var_info expr debug_loc at_end
  |> nonnull "LLVMDIBuilderInsertDeclareAtEnd"
;;

let di_insert_dbg_value_at_end ~builder ~value ~var_info ~expr ~debug_loc ~at_end =
  R.DIB.insert_dbg_value_at_end builder value var_info expr debug_loc at_end
  |> nonnull "LLVMDIBuilderInsertDbgValueAtEnd"
;;

(* Linker *)
let link_modules ~dst ~src =
  match R.Linker.link_modules2 dst src with
  | 0 -> ()
  | _ -> raise (Llvm_error "LLVMLinkModules2 failed")
;;

(* Object file / sections *)
let object_file_create buf =
  R.Object.create_object_file buf |> nonnull "LLVMCreateObjectFile"
;;

let object_file_dispose = R.Object.dispose_object_file
let section_iterator_create obj = R.Object.get_sections obj |> nonnull "LLVMGetSections"
let section_iterator_dispose = R.Object.dispose_section_iterator

let rec section_iter_list obj it acc =
  if R.Object.is_section_iterator_at_end obj it = 0
  then (
    let name =
      let raw = R.Object.get_section_name it in
      if to_voidp raw = Ctypes.null then "" else coerce (ptr char) string raw
    in
    let size64 = R.Object.get_section_size it |> UInt64.to_int64 in
    let contents =
      let raw = R.Object.get_section_contents it in
      let len = Int64.to_int size64 in
      if to_voidp raw = Ctypes.null || len <= 0
      then Bytes.create 0
      else Bytes.of_string (string_from_ptr raw ~length:len)
    in
    R.Object.move_to_next_section it;
    section_iter_list obj it ((name, size64, contents) :: acc))
  else List.rev acc
;;

(* OrcJIT LLJIT *)
let orc_lljit_create () =
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let rc = R.OrcJit.lljit_create out in
  if rc = 0
  then !@out |> nonnull "LLVMOrcCreateLLJIT"
  else raise (Llvm_error "LLVMOrcCreateLLJIT failed")
;;

let orc_lljit_dispose j =
  match R.OrcJit.lljit_dispose j with
  | 0 -> ()
  | _ -> raise (Llvm_error "LLVMOrcDisposeLLJIT failed")
;;

let orc_lljit_get_main_jit_dylib j =
  R.OrcJit.lljit_get_main_jit_dylib j |> nonnull "LLVMOrcLLJITGetMainJITDylib"
;;

let orc_thread_safe_context_create () =
  R.OrcJit.thread_safe_context_create () |> nonnull "LLVMOrcCreateNewThreadSafeContext"
;;

let orc_thread_safe_context_dispose = R.OrcJit.thread_safe_context_dispose

let orc_thread_safe_module_create m ctx =
  R.OrcJit.thread_safe_module_create m ctx |> nonnull "LLVMOrcCreateNewThreadSafeModule"
;;

let orc_lljit_add_llvm_ir_module j jd tsm =
  match R.OrcJit.lljit_add_llvm_ir_module j jd tsm with
  | 0 -> ()
  | _ -> raise (Llvm_error "LLVMOrcLLJITAddLLVMIRModule failed")
;;

let orc_lljit_lookup j symbol =
  let out = allocate uint64_t (UInt64.of_int 0) in
  match R.OrcJit.lljit_lookup j symbol out with
  | 0 -> UInt64.to_int64 !@out
  | _ -> raise (Llvm_error "LLVMOrcLLJITLookup failed")
;;

(* Memory buffers *)
let memory_buffer_of_file path =
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let rc = R.MemoryBuffer.of_file path out msg in
  if rc = 0
  then !@out |> nonnull "LLVMCreateMemoryBufferWithContentsOfFile"
  else (
    let raw = !@msg in
    let err =
      if to_voidp raw = Ctypes.null
      then "failed to read file"
      else coerce (ptr char) string raw
    in
    if to_voidp raw <> Ctypes.null then R.Printing.dispose_message raw;
    raise (Llvm_error err))
;;

let memory_buffer_of_string ?(name = "") s =
  R.MemoryBuffer.of_string s name |> nonnull "LLVMCreateMemoryBufferWithMemoryRangeCopy"
;;

let memory_buffer_dispose = R.MemoryBuffer.dispose

let memory_buffer_to_string buf =
  let start = R.MemoryBuffer.get_start buf in
  let size = R.MemoryBuffer.get_size buf |> Size_t.to_int in
  string_from_ptr start ~length:size
;;

(* IR / bitcode *)
let parse_ir_in_context ctx buffer =
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let rc = R.IRReader.parse_ir_in_context ctx buffer out msg in
  if rc = 0
  then !@out |> nonnull "LLVMParseIRInContext"
  else (
    let raw = !@msg in
    let err =
      if to_voidp raw = Ctypes.null
      then "LLVMParseIRInContext failed"
      else coerce (ptr char) string raw
    in
    if to_voidp raw <> Ctypes.null then R.Printing.dispose_message raw;
    raise (Llvm_error err))
;;

let bitcode_write_to_file m path =
  let rc = R.Bitcode.write_to_file m path in
  if rc = 0 then () else raise (Llvm_error "LLVMWriteBitcodeToFile failed")
;;

let bitcode_write_to_memory_buffer m =
  R.Bitcode.write_to_memory_buffer m |> nonnull "LLVMWriteBitcodeToMemoryBuffer"
;;

let bitcode_parse_in_context ctx buffer =
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let rc = R.Bitcode.parse_bitcode_in_context ctx buffer out in
  if rc = 0
  then !@out |> nonnull "LLVMParseBitcodeInContext2"
  else raise (Llvm_error "LLVMParseBitcodeInContext2 failed")
;;

(* Target and target machine *)
let initialize_native_target () =
  match R.Target.initialize_native_target () with
  | 0 -> ()
  | _ -> raise (Llvm_error "LLVMInitializeNativeTarget failed")
;;

let initialize_native_asm_printer () =
  match R.Target.initialize_native_asm_printer () with
  | 0 -> ()
  | _ -> raise (Llvm_error "LLVMInitializeNativeAsmPrinter failed")
;;

let initialize_native_asm_parser () =
  match R.Target.initialize_native_asm_parser () with
  | 0 -> ()
  | _ -> raise (Llvm_error "LLVMInitializeNativeAsmParser failed")
;;

let get_default_triple () =
  let raw = R.Target.get_default_triple () in
  if to_voidp raw = Ctypes.null
  then ""
  else (
    let s = coerce (ptr char) string raw in
    R.Printing.dispose_message raw;
    s)
;;

let get_target_from_triple triple =
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let rc = R.Target.get_target_from_triple triple out msg in
  if rc = 0
  then !@out |> nonnull "LLVMGetTargetFromTriple"
  else (
    let raw = !@msg in
    let err =
      if to_voidp raw = Ctypes.null
      then "LLVMGetTargetFromTriple failed"
      else coerce (ptr char) string raw
    in
    if to_voidp raw <> Ctypes.null then R.Printing.dispose_message raw;
    raise (Llvm_error err))
;;

let get_target_name tgt =
  let raw = R.Target.get_target_name tgt in
  if to_voidp raw = Ctypes.null then "" else coerce (ptr char) string raw
;;

let get_target_description tgt =
  let raw = R.Target.get_target_description tgt in
  if to_voidp raw = Ctypes.null then "" else coerce (ptr char) string raw
;;

let target_machine_create
      ~target
      ~triple
      ~cpu
      ~features
      ~opt_level
      ~reloc_mode
      ~code_model
  =
  R.TargetMachine.create target triple cpu features opt_level reloc_mode code_model
  |> nonnull "LLVMCreateTargetMachine"
;;

let target_machine_dispose = R.TargetMachine.dispose

let target_machine_create_data_layout tm =
  R.TargetMachine.create_target_data_layout tm |> nonnull "LLVMCreateTargetDataLayout"
;;

let target_machine_get_triple tm =
  let raw = R.TargetMachine.get_triple tm in
  if to_voidp raw = Ctypes.null
  then ""
  else (
    let s = coerce (ptr char) string raw in
    R.Printing.dispose_message raw;
    s)
;;

let target_machine_emit_to_memory_buffer tm m ~file_type =
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let rc = R.TargetMachine.emit_to_memory_buffer tm m file_type msg out in
  if rc = 0
  then !@out |> nonnull "LLVMTargetMachineEmitToMemoryBuffer"
  else (
    let raw = !@msg in
    let err =
      if to_voidp raw = Ctypes.null
      then "LLVMTargetMachineEmitToMemoryBuffer failed"
      else coerce (ptr char) string raw
    in
    if to_voidp raw <> Ctypes.null then R.Printing.dispose_message raw;
    raise (Llvm_error err))
;;

(* Execution engine *)
let link_in_mcjit = R.ExecutionEngine.link_in_mcjit

let execution_engine_create_for_module m =
  let out = allocate (ptr void) (from_voidp void Ctypes.null) in
  let msg = allocate (ptr char) (from_voidp char Ctypes.null) in
  let rc = R.ExecutionEngine.create_execution_engine_for_module out m msg in
  if rc = 0
  then !@out |> nonnull "LLVMCreateExecutionEngineForModule"
  else (
    let raw = !@msg in
    let err =
      if to_voidp raw = Ctypes.null
      then "LLVMCreateExecutionEngineForModule failed"
      else coerce (ptr char) string raw
    in
    if to_voidp raw <> Ctypes.null then R.Printing.dispose_message raw;
    raise (Llvm_error err))
;;

let execution_engine_dispose = R.ExecutionEngine.dispose

let execution_engine_get_function_address ee name =
  R.ExecutionEngine.get_function_address ee name |> UInt64.to_int64
;;
