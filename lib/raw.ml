open Ctypes
open Support

module Lib = struct
  (* Linux LLVM 21 shared object names. *)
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

(* Opaque handle aliases match LLVM-C typedefs. *)
type context = unit ptr
type module_ = unit ptr
type builder = unit ptr
type value = unit ptr
type typ = unit ptr
type basic_block = unit ptr
type memory_buffer = unit ptr
type pass_manager = unit ptr
type target = unit ptr
type target_machine = unit ptr
type target_data = unit ptr
type execution_engine = unit ptr
type pass_manager_builder = unit ptr
type attribute = unit ptr
type metadata = unit ptr
type object_file = unit ptr
type section_iterator = unit ptr
type orc_lljit = unit ptr
type orc_jit_dylib = unit ptr
type orc_thread_safe_module = unit ptr
type orc_thread_safe_context = unit ptr
type di_builder = unit ptr

module Core = struct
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

  let set_data_layout =
    Lib.foreign "LLVMSetDataLayout" (ptr void @-> string @-> returning void)
  ;;

  let set_target = Lib.foreign "LLVMSetTarget" (ptr void @-> string @-> returning void)

  (* Types *)
  let void_type = Lib.foreign "LLVMVoidTypeInContext" (ptr void @-> returning (ptr void))
  let label_type = Lib.foreign "LLVMLabelTypeInContext" (ptr void @-> returning (ptr void))
  let int1_type = Lib.foreign "LLVMInt1TypeInContext" (ptr void @-> returning (ptr void))
  let int8_type = Lib.foreign "LLVMInt8TypeInContext" (ptr void @-> returning (ptr void))
  let int16_type = Lib.foreign "LLVMInt16TypeInContext" (ptr void @-> returning (ptr void))
  let int32_type = Lib.foreign "LLVMInt32TypeInContext" (ptr void @-> returning (ptr void))
  let int64_type = Lib.foreign "LLVMInt64TypeInContext" (ptr void @-> returning (ptr void))

  let int128_type =
    Lib.foreign "LLVMInt128TypeInContext" (ptr void @-> returning (ptr void))
  ;;

  let float_type = Lib.foreign "LLVMFloatTypeInContext" (ptr void @-> returning (ptr void))

  let double_type =
    Lib.foreign "LLVMDoubleTypeInContext" (ptr void @-> returning (ptr void))
  ;;

  let pointer_type =
    Lib.foreign "LLVMPointerType" (ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let struct_type =
    Lib.foreign
      "LLVMStructTypeInContext"
      (ptr void @-> ptr (ptr void) @-> uint32_t @-> int @-> returning (ptr void))
  ;;

  let array_type =
    Lib.foreign "LLVMArrayType" (ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let function_type =
    Lib.foreign
      "LLVMFunctionType"
      (ptr void @-> ptr (ptr void) @-> uint32_t @-> int @-> returning (ptr void))
  ;;

  (* Constants *)
  let const_int =
    Lib.foreign "LLVMConstInt" (ptr void @-> uint64_t @-> int @-> returning (ptr void))
  ;;

  let const_null = Lib.foreign "LLVMConstNull" (ptr void @-> returning (ptr void))

  let const_pointer_null =
    Lib.foreign "LLVMConstPointerNull" (ptr void @-> returning (ptr void))
  ;;

  let const_string =
    Lib.foreign
      "LLVMConstStringInContext"
      (ptr void @-> string @-> uint32_t @-> int @-> returning (ptr void))
  ;;

  let const_struct =
    Lib.foreign
      "LLVMConstStructInContext"
      (ptr void @-> ptr (ptr void) @-> uint32_t @-> int @-> returning (ptr void))
  ;;

  let const_array =
    Lib.foreign
      "LLVMConstArray"
      (ptr void @-> ptr (ptr void) @-> uint32_t @-> returning (ptr void))
  ;;

  (* Global and function definitions *)
  let add_function =
    Lib.foreign
      "LLVMAddFunction"
      (ptr void @-> string @-> ptr void @-> returning (ptr void))
  ;;

  let add_global =
    Lib.foreign "LLVMAddGlobal" (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let set_initializer =
    Lib.foreign "LLVMSetInitializer" (ptr void @-> ptr void @-> returning void)
  ;;

  (* Basic blocks *)
  let append_basic_block =
    Lib.foreign
      "LLVMAppendBasicBlockInContext"
      (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let insert_basic_block =
    Lib.foreign
      "LLVMInsertBasicBlockInContext"
      (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  (* Builder *)
  let create_builder =
    Lib.foreign "LLVMCreateBuilderInContext" (ptr void @-> returning (ptr void))
  ;;

  let dispose_builder = Lib.foreign "LLVMDisposeBuilder" (ptr void @-> returning void)

  let position_builder_at_end =
    Lib.foreign "LLVMPositionBuilderAtEnd" (ptr void @-> ptr void @-> returning void)
  ;;

  (* Instruction builders *)
  let build_add =
    Lib.foreign
      "LLVMBuildAdd"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_sub =
    Lib.foreign
      "LLVMBuildSub"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_mul =
    Lib.foreign
      "LLVMBuildMul"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_udiv =
    Lib.foreign
      "LLVMBuildUDiv"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_sdiv =
    Lib.foreign
      "LLVMBuildSDiv"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_urem =
    Lib.foreign
      "LLVMBuildURem"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_srem =
    Lib.foreign
      "LLVMBuildSRem"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_fadd =
    Lib.foreign
      "LLVMBuildFAdd"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_fsub =
    Lib.foreign
      "LLVMBuildFSub"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_fmul =
    Lib.foreign
      "LLVMBuildFMul"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_fdiv =
    Lib.foreign
      "LLVMBuildFDiv"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_neg =
    Lib.foreign "LLVMBuildNeg" (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_not =
    Lib.foreign "LLVMBuildNot" (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_icmp =
    Lib.foreign
      "LLVMBuildICmp"
      (ptr void @-> int @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_fcmp =
    Lib.foreign
      "LLVMBuildFCmp"
      (ptr void @-> int @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_select =
    Lib.foreign
      "LLVMBuildSelect"
      (ptr void @-> ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_load2 =
    Lib.foreign
      "LLVMBuildLoad2"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let build_store =
    Lib.foreign
      "LLVMBuildStore"
      (ptr void @-> ptr void @-> ptr void @-> returning (ptr void))
  ;;

  let build_gep2 =
    Lib.foreign
      "LLVMBuildGEP2"
      (ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr (ptr void)
       @-> uint32_t
       @-> string
       @-> returning (ptr void))
  ;;

  let build_bitcast =
    Lib.foreign
      "LLVMBuildBitCast"
      (ptr void @-> ptr void @-> ptr void @-> string @-> returning (ptr void))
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

  let build_phi =
    Lib.foreign "LLVMBuildPhi" (ptr void @-> ptr void @-> string @-> returning (ptr void))
  ;;

  let add_incoming =
    Lib.foreign
      "LLVMAddIncoming"
      (ptr void @-> ptr (ptr void) @-> ptr (ptr void) @-> uint32_t @-> returning void)
  ;;

  let build_ret =
    Lib.foreign "LLVMBuildRet" (ptr void @-> ptr void @-> returning (ptr void))
  ;;

  let build_ret_void = Lib.foreign "LLVMBuildRetVoid" (ptr void @-> returning (ptr void))
  let build_br = Lib.foreign "LLVMBuildBr" (ptr void @-> ptr void @-> returning (ptr void))

  let build_cond_br =
    Lib.foreign
      "LLVMBuildCondBr"
      (ptr void @-> ptr void @-> ptr void @-> ptr void @-> returning (ptr void))
  ;;

  (* Accessors *)
  let get_param =
    Lib.foreign "LLVMGetParam" (ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let get_named_function =
    Lib.foreign "LLVMGetNamedFunction" (ptr void @-> string @-> returning (ptr void))
  ;;

  let get_insert_block =
    Lib.foreign "LLVMGetInsertBlock" (ptr void @-> returning (ptr void))
  ;;

  let set_subprogram =
    Lib.foreign "LLVMSetSubprogram" (ptr void @-> ptr void @-> returning void)
  ;;

  let set_current_debug_location =
    Lib.foreign "LLVMSetCurrentDebugLocation2" (ptr void @-> ptr void @-> returning void)
  ;;

  let value_as_metadata =
    Lib.foreign "LLVMValueAsMetadata" (ptr void @-> returning (ptr void))
  ;;

  let metadata_as_value =
    Lib.foreign "LLVMMetadataAsValue" (ptr void @-> ptr void @-> returning (ptr void))
  ;;
end

module Analysis = struct
  let verify_module =
    Lib.foreign "LLVMVerifyModule" (ptr void @-> int @-> ptr (ptr char) @-> returning int)
  ;;
end

module Printing = struct
  let print_module_to_string =
    Lib.foreign "LLVMPrintModuleToString" (ptr void @-> returning (ptr char))
  ;;

  let dispose_message = Lib.foreign "LLVMDisposeMessage" (ptr char @-> returning void)
end

module PassManager = struct
  let create = Lib.foreign "LLVMCreatePassManager" (void @-> returning (ptr void))
  let run = Lib.foreign "LLVMRunPassManager" (ptr void @-> ptr void @-> returning int)
  let dispose = Lib.foreign "LLVMDisposePassManager" (ptr void @-> returning void)
end

module PassManagerBuilder = struct
  let foreign_opt name typ =
    lazy
      (try Some (Foreign.foreign ~from:(Lazy.force Lib.handle) name typ) with
       | Dl.DL_error _ -> None)
  ;;

  let create_fn =
    foreign_opt "LLVMPassManagerBuilderCreate" (void @-> returning (ptr void))
  ;;

  let create () =
    match Lazy.force create_fn with
    | Some f -> f ()
    | None -> raise (Llvm_error "LLVMPassManagerBuilderCreate not available")
  ;;

  let set_opt_level_fn =
    foreign_opt
      "LLVMPassManagerBuilderSetOptLevel"
      (ptr void @-> uint32_t @-> returning void)
  ;;

  let set_opt_level b lvl =
    match Lazy.force set_opt_level_fn with
    | Some f -> f b lvl
    | None -> raise (Llvm_error "LLVMPassManagerBuilderSetOptLevel not available")
  ;;

  let set_size_level_fn =
    foreign_opt
      "LLVMPassManagerBuilderSetSizeLevel"
      (ptr void @-> uint32_t @-> returning void)
  ;;

  let set_size_level b lvl =
    match Lazy.force set_size_level_fn with
    | Some f -> f b lvl
    | None -> raise (Llvm_error "LLVMPassManagerBuilderSetSizeLevel not available")
  ;;

  let set_disable_unroll_loops_fn =
    foreign_opt
      "LLVMPassManagerBuilderSetDisableUnrollLoops"
      (ptr void @-> int @-> returning void)
  ;;

  let set_disable_unroll_loops b flag =
    match Lazy.force set_disable_unroll_loops_fn with
    | Some f -> f b flag
    | None ->
      raise (Llvm_error "LLVMPassManagerBuilderSetDisableUnrollLoops not available")
  ;;

  let set_disable_simplify_lib_calls_fn =
    foreign_opt
      "LLVMPassManagerBuilderSetDisableSimplifyLibCalls"
      (ptr void @-> int @-> returning void)
  ;;

  let set_disable_simplify_lib_calls b flag =
    match Lazy.force set_disable_simplify_lib_calls_fn with
    | Some f -> f b flag
    | None ->
      raise (Llvm_error "LLVMPassManagerBuilderSetDisableSimplifyLibCalls not available")
  ;;

  let use_inliner_with_threshold_fn =
    foreign_opt
      "LLVMPassManagerBuilderUseInlinerWithThreshold"
      (ptr void @-> uint32_t @-> returning void)
  ;;

  let use_inliner_with_threshold b thr =
    match Lazy.force use_inliner_with_threshold_fn with
    | Some f -> f b thr
    | None ->
      raise (Llvm_error "LLVMPassManagerBuilderUseInlinerWithThreshold not available")
  ;;

  let populate_module_pass_manager_fn =
    foreign_opt
      "LLVMPassManagerBuilderPopulateModulePassManager"
      (ptr void @-> ptr void @-> returning void)
  ;;

  let populate_module_pass_manager b pm =
    match Lazy.force populate_module_pass_manager_fn with
    | Some f -> f b pm
    | None ->
      raise (Llvm_error "LLVMPassManagerBuilderPopulateModulePassManager not available")
  ;;

  let populate_function_pass_manager_fn =
    foreign_opt
      "LLVMPassManagerBuilderPopulateFunctionPassManager"
      (ptr void @-> ptr void @-> returning void)
  ;;

  let populate_function_pass_manager b pm =
    match Lazy.force populate_function_pass_manager_fn with
    | Some f -> f b pm
    | None ->
      raise (Llvm_error "LLVMPassManagerBuilderPopulateFunctionPassManager not available")
  ;;

  let dispose_fn =
    foreign_opt "LLVMPassManagerBuilderDispose" (ptr void @-> returning void)
  ;;

  let dispose b =
    match Lazy.force dispose_fn with
    | Some f -> f b
    | None -> ()
  ;;
end

module Attributes = struct
  let foreign_opt name typ =
    lazy
      (try Some (Foreign.foreign ~from:(Lazy.force Lib.handle) name typ) with
       | Dl.DL_error _ -> None)
  ;;

  let create_enum_attribute =
    Lib.foreign
      "LLVMCreateEnumAttribute"
      (ptr void @-> uint32_t @-> uint64_t @-> returning (ptr void))
  ;;

  let create_string_attribute =
    Lib.foreign
      "LLVMCreateStringAttribute"
      (ptr void @-> string @-> uint32_t @-> string @-> uint32_t @-> returning (ptr void))
  ;;

  let get_enum_attribute_kind_for_name =
    Lib.foreign
      "LLVMGetEnumAttributeKindForName"
      (string @-> size_t @-> returning uint32_t)
  ;;

  let get_last_enum_attribute_kind =
    Lib.foreign "LLVMGetLastEnumAttributeKind" (void @-> returning uint32_t)
  ;;

  let get_enum_attribute_value =
    Lib.foreign "LLVMGetEnumAttributeValue" (ptr void @-> returning uint64_t)
  ;;

  let get_string_attribute_value =
    Lib.foreign
      "LLVMGetStringAttributeValue"
      (ptr void @-> ptr size_t @-> returning (ptr char))
  ;;

  let add_attribute_at_index =
    Lib.foreign
      "LLVMAddAttributeAtIndex"
      (ptr void @-> uint32_t @-> ptr void @-> returning void)
  ;;

  let get_attribute_count_at_index =
    Lib.foreign
      "LLVMGetAttributeCountAtIndex"
      (ptr void @-> uint32_t @-> returning uint32_t)
  ;;

  let get_attributes_at_index =
    Lib.foreign
      "LLVMGetAttributesAtIndex"
      (ptr void @-> uint32_t @-> ptr (ptr void) @-> returning void)
  ;;

  let add_function_attr_fn =
    foreign_opt "LLVMAddFunctionAttr" (ptr void @-> ptr void @-> returning void)
  ;;

  let add_function_attr fn attr =
    match Lazy.force add_function_attr_fn with
    | Some f -> f fn attr
    | None -> raise (Llvm_error "LLVMAddFunctionAttr not available")
  ;;

  let add_return_attr_fn =
    foreign_opt "LLVMAddReturnAttr" (ptr void @-> ptr void @-> returning void)
  ;;

  let add_return_attr fn attr =
    match Lazy.force add_return_attr_fn with
    | Some f -> f fn attr
    | None -> raise (Llvm_error "LLVMAddReturnAttr not available")
  ;;

  let add_param_attr_fn =
    foreign_opt "LLVMAddParamAttr" (ptr void @-> uint32_t @-> ptr void @-> returning void)
  ;;

  let add_param_attr fn idx attr =
    match Lazy.force add_param_attr_fn with
    | Some f -> f fn idx attr
    | None -> raise (Llvm_error "LLVMAddParamAttr not available")
  ;;

  let remove_enum_attribute_at_index =
    Lib.foreign
      "LLVMRemoveEnumAttributeAtIndex"
      (ptr void @-> uint32_t @-> uint32_t @-> returning void)
  ;;

  let remove_string_attribute_at_index =
    Lib.foreign
      "LLVMRemoveStringAttributeAtIndex"
      (ptr void @-> uint32_t @-> string @-> uint32_t @-> returning void)
  ;;
end

module Metadata = struct
  let md_string_in_context =
    Lib.foreign
      "LLVMMDStringInContext"
      (ptr void @-> string @-> uint32_t @-> returning (ptr void))
  ;;

  let md_node_in_context =
    Lib.foreign
      "LLVMMDNodeInContext"
      (ptr void @-> ptr (ptr void) @-> uint32_t @-> returning (ptr void))
  ;;

  let get_md_kind_id_in_context =
    Lib.foreign
      "LLVMGetMDKindIDInContext"
      (ptr void @-> string @-> uint32_t @-> returning uint32_t)
  ;;

  let set_metadata =
    Lib.foreign "LLVMSetMetadata" (ptr void @-> uint32_t @-> ptr void @-> returning void)
  ;;

  let add_named_metadata_operand =
    Lib.foreign
      "LLVMAddNamedMetadataOperand"
      (ptr void @-> string @-> ptr void @-> returning void)
  ;;

  let get_named_metadata_num_operands =
    Lib.foreign
      "LLVMGetNamedMetadataNumOperands"
      (ptr void @-> string @-> returning uint32_t)
  ;;

  let get_named_metadata_operands =
    Lib.foreign
      "LLVMGetNamedMetadataOperands"
      (ptr void @-> string @-> ptr (ptr void) @-> returning void)
  ;;
end

module DIB = struct
  let foreign_opt name typ =
    lazy
      (try Some (Foreign.foreign ~from:(Lazy.force Lib.handle) name typ) with
       | Dl.DL_error _ -> None)
  ;;

  let create = Lib.foreign "LLVMCreateDIBuilder" (ptr void @-> returning (ptr void))
  let dispose = Lib.foreign "LLVMDisposeDIBuilder" (ptr void @-> returning void)
  let finalize = Lib.foreign "LLVMDIBuilderFinalize" (ptr void @-> returning void)

  let create_file =
    Lib.foreign
      "LLVMDIBuilderCreateFile"
      (ptr void @-> string @-> size_t @-> string @-> size_t @-> returning (ptr void))
  ;;

  let create_compile_unit =
    Lib.foreign
      "LLVMDIBuilderCreateCompileUnit"
      (ptr void
       @-> uint32_t
       @-> ptr void
       @-> string
       @-> size_t
       @-> int
       @-> string
       @-> size_t
       @-> uint32_t
       @-> string
       @-> size_t
       @-> uint32_t
       @-> uint64_t
       @-> int
       @-> int
       @-> string
       @-> size_t
       @-> string
       @-> size_t
       @-> returning (ptr void))
  ;;

  let create_subroutine_type =
    Lib.foreign
      "LLVMDIBuilderCreateSubroutineType"
      (ptr void
       @-> ptr void
       @-> ptr (ptr void)
       @-> uint32_t
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let create_basic_type =
    Lib.foreign
      "LLVMDIBuilderCreateBasicType"
      (ptr void
       @-> string
       @-> size_t
       @-> uint64_t
       @-> uint32_t
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let create_pointer_type =
    Lib.foreign
      "LLVMDIBuilderCreatePointerType"
      (ptr void
       @-> ptr void
       @-> uint64_t
       @-> uint64_t
       @-> uint32_t
       @-> string
       @-> size_t
       @-> returning (ptr void))
  ;;

  let create_typedef =
    Lib.foreign
      "LLVMDIBuilderCreateTypedef"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint32_t
       @-> ptr void
       @-> uint32_t
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let create_namespace =
    Lib.foreign
      "LLVMDIBuilderCreateNameSpace"
      (ptr void @-> ptr void @-> string @-> size_t @-> int @-> returning (ptr void))
  ;;

  let create_lexical_block_file =
    Lib.foreign
      "LLVMDIBuilderCreateLexicalBlockFile"
      (ptr void @-> ptr void @-> ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let create_array_type =
    Lib.foreign
      "LLVMDIBuilderCreateArrayType"
      (ptr void
       @-> uint64_t
       @-> uint32_t
       @-> ptr void
       @-> ptr void
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let get_or_create_type_array =
    Lib.foreign
      "LLVMDIBuilderGetOrCreateTypeArray"
      (ptr void @-> ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let get_or_create_array =
    Lib.foreign
      "LLVMDIBuilderGetOrCreateArray"
      (ptr void @-> ptr void @-> uint32_t @-> returning (ptr void))
  ;;

  let create_struct_type =
    Lib.foreign
      "LLVMDIBuilderCreateStructType"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint64_t
       @-> uint64_t
       @-> uint32_t
       @-> uint32_t
       @-> ptr void
       @-> ptr void
       @-> uint32_t
       @-> uint32_t
       @-> ptr void
       @-> string
       @-> size_t
       @-> returning (ptr void))
  ;;

  let create_member_type =
    Lib.foreign
      "LLVMDIBuilderCreateMemberType"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint32_t
       @-> uint64_t
       @-> uint64_t
       @-> uint32_t
       @-> ptr void
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let create_class_type =
    Lib.foreign
      "LLVMDIBuilderCreateClassType"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint32_t
       @-> uint64_t
       @-> uint64_t
       @-> uint32_t
       @-> ptr void
       @-> ptr void
       @-> uint32_t
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> returning (ptr void))
  ;;

  let create_union_type =
    Lib.foreign
      "LLVMDIBuilderCreateUnionType"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint32_t
       @-> uint64_t
       @-> uint32_t
       @-> uint32_t
       @-> ptr void
       @-> uint32_t
       @-> string
       @-> size_t
       @-> returning (ptr void))
  ;;

  let create_constant_value_expression =
    Lib.foreign
      "LLVMDIBuilderCreateConstantValueExpression"
      (ptr void @-> int64_t @-> returning (ptr void))
  ;;

  let create_expression_fragment_fn =
    foreign_opt
      "LLVMDIBuilderCreateExpressionFragment"
      (ptr void @-> ptr void @-> uint32_t @-> uint32_t @-> returning (ptr void))
  ;;

  let create_expression_fragment dib expr offset_in_bits size_in_bits =
    match Lazy.force create_expression_fragment_fn with
    | Some f -> f dib expr offset_in_bits size_in_bits
    | None -> raise (Llvm_error "LLVMDIBuilderCreateExpressionFragment not available")
  ;;

  let create_function =
    Lib.foreign
      "LLVMDIBuilderCreateFunction"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint32_t
       @-> ptr void
       @-> int
       @-> int
       @-> uint32_t
       @-> uint32_t
       @-> int
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> returning (ptr void))
  ;;

  let create_lexical_block =
    Lib.foreign
      "LLVMDIBuilderCreateLexicalBlock"
      (ptr void
       @-> ptr void
       @-> ptr void
       @-> uint32_t
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let create_debug_location =
    Lib.foreign
      "LLVMDIBuilderCreateDebugLocation"
      (ptr void
       @-> uint32_t
       @-> uint32_t
       @-> ptr void
       @-> ptr void
       @-> returning (ptr void))
  ;;

  let create_auto_variable =
    Lib.foreign
      "LLVMDIBuilderCreateAutoVariable"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> ptr void
       @-> uint32_t
       @-> ptr void
       @-> int
       @-> uint32_t
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let create_expression =
    Lib.foreign
      "LLVMDIBuilderCreateExpression"
      (ptr void @-> ptr int64_t @-> size_t @-> returning (ptr void))
  ;;

  let create_parameter_variable =
    Lib.foreign
      "LLVMDIBuilderCreateParameterVariable"
      (ptr void
       @-> ptr void
       @-> string
       @-> size_t
       @-> uint32_t
       @-> ptr void
       @-> uint32_t
       @-> ptr void
       @-> int
       @-> uint32_t
       @-> returning (ptr void))
  ;;

  let insert_declare_at_end =
    Lib.foreign
      "LLVMDIBuilderInsertDeclareRecordAtEnd"
      (ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> returning (ptr void))
  ;;

  let insert_dbg_value_at_end =
    Lib.foreign
      "LLVMDIBuilderInsertDbgValueRecordAtEnd"
      (ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> ptr void
       @-> returning (ptr void))
  ;;
end

module Linker = struct
  let link_modules2 =
    Lib.foreign "LLVMLinkModules2" (ptr void @-> ptr void @-> returning int)
  ;;
end

module Object = struct
  let create_object_file =
    Lib.foreign "LLVMCreateObjectFile" (ptr void @-> returning (ptr void))
  ;;

  let dispose_object_file =
    Lib.foreign "LLVMDisposeObjectFile" (ptr void @-> returning void)
  ;;

  let get_sections = Lib.foreign "LLVMGetSections" (ptr void @-> returning (ptr void))

  let dispose_section_iterator =
    Lib.foreign "LLVMDisposeSectionIterator" (ptr void @-> returning void)
  ;;

  let is_section_iterator_at_end =
    Lib.foreign "LLVMIsSectionIteratorAtEnd" (ptr void @-> ptr void @-> returning int)
  ;;

  let move_to_next_section =
    Lib.foreign "LLVMMoveToNextSection" (ptr void @-> returning void)
  ;;

  let get_section_name =
    Lib.foreign "LLVMGetSectionName" (ptr void @-> returning (ptr char))
  ;;

  let get_section_size = Lib.foreign "LLVMGetSectionSize" (ptr void @-> returning uint64_t)

  let get_section_contents =
    Lib.foreign "LLVMGetSectionContents" (ptr void @-> returning (ptr char))
  ;;
end

module OrcJit = struct
  let lljit_create = Lib.foreign "LLVMOrcCreateLLJIT" (ptr (ptr void) @-> returning int)
  let lljit_dispose = Lib.foreign "LLVMOrcDisposeLLJIT" (ptr void @-> returning int)

  let lljit_get_main_jit_dylib =
    Lib.foreign "LLVMOrcLLJITGetMainJITDylib" (ptr void @-> returning (ptr void))
  ;;

  let thread_safe_context_create =
    Lib.foreign "LLVMOrcCreateNewThreadSafeContext" (void @-> returning (ptr void))
  ;;

  let thread_safe_context_dispose =
    Lib.foreign "LLVMOrcDisposeThreadSafeContext" (ptr void @-> returning void)
  ;;

  let thread_safe_module_create =
    Lib.foreign
      "LLVMOrcCreateNewThreadSafeModule"
      (ptr void @-> ptr void @-> returning (ptr void))
  ;;

  let lljit_add_llvm_ir_module =
    Lib.foreign
      "LLVMOrcLLJITAddLLVMIRModule"
      (ptr void @-> ptr void @-> ptr void @-> returning int)
  ;;

  let lljit_lookup =
    Lib.foreign
      "LLVMOrcLLJITLookup"
      (ptr void @-> string @-> ptr uint64_t @-> returning int)
  ;;
end

module MemoryBuffer = struct
  let of_file =
    Lib.foreign
      "LLVMCreateMemoryBufferWithContentsOfFile"
      (string @-> ptr (ptr void) @-> ptr (ptr char) @-> returning int)
  ;;

  let of_string =
    Lib.foreign
      "LLVMCreateMemoryBufferWithMemoryRangeCopy"
      (string @-> string @-> returning (ptr void))
  ;;

  let dispose = Lib.foreign "LLVMDisposeMemoryBuffer" (ptr void @-> returning void)
  let get_start = Lib.foreign "LLVMGetBufferStart" (ptr void @-> returning (ptr char))
  let get_size = Lib.foreign "LLVMGetBufferSize" (ptr void @-> returning size_t)
end

module IRReader = struct
  let parse_ir_in_context =
    Lib.foreign
      "LLVMParseIRInContext"
      (ptr void @-> ptr void @-> ptr (ptr void) @-> ptr (ptr char) @-> returning int)
  ;;
end

module Bitcode = struct
  let write_to_file =
    Lib.foreign "LLVMWriteBitcodeToFile" (ptr void @-> string @-> returning int)
  ;;

  let write_to_memory_buffer =
    Lib.foreign "LLVMWriteBitcodeToMemoryBuffer" (ptr void @-> returning (ptr void))
  ;;

  let parse_bitcode_in_context =
    Lib.foreign
      "LLVMParseBitcodeInContext2"
      (ptr void @-> ptr void @-> ptr (ptr void) @-> returning int)
  ;;
end

module Target = struct
  let foreign_opt name typ =
    lazy
      (try Some (Foreign.foreign ~from:(Lazy.force Lib.handle) name typ) with
       | Dl.DL_error _ -> None)
  ;;

  let initialize_native_target_fn =
    foreign_opt "LLVMInitializeNativeTarget" (void @-> returning int)
  ;;

  let initialize_native_target () =
    match Lazy.force initialize_native_target_fn with
    | Some f -> f ()
    | None -> raise (Llvm_error "LLVMInitializeNativeTarget not available")
  ;;

  let initialize_native_asm_printer_fn =
    foreign_opt "LLVMInitializeNativeAsmPrinter" (void @-> returning int)
  ;;

  let initialize_native_asm_printer () =
    match Lazy.force initialize_native_asm_printer_fn with
    | Some f -> f ()
    | None -> raise (Llvm_error "LLVMInitializeNativeAsmPrinter not available")
  ;;

  let initialize_native_asm_parser_fn =
    foreign_opt "LLVMInitializeNativeAsmParser" (void @-> returning int)
  ;;

  let initialize_native_asm_parser () =
    match Lazy.force initialize_native_asm_parser_fn with
    | Some f -> f ()
    | None -> raise (Llvm_error "LLVMInitializeNativeAsmParser not available")
  ;;

  let get_default_triple =
    Lib.foreign "LLVMGetDefaultTargetTriple" (void @-> returning (ptr char))
  ;;

  let get_target_from_triple =
    Lib.foreign
      "LLVMGetTargetFromTriple"
      (string @-> ptr (ptr void) @-> ptr (ptr char) @-> returning int)
  ;;

  let get_target_name = Lib.foreign "LLVMGetTargetName" (ptr void @-> returning (ptr char))

  let get_target_description =
    Lib.foreign "LLVMGetTargetDescription" (ptr void @-> returning (ptr char))
  ;;
end

module TargetMachine = struct
  (* Enums are passed as ints to keep the binding light-weight. *)
  let create =
    Lib.foreign
      "LLVMCreateTargetMachine"
      (ptr void
       @-> string
       @-> string
       @-> string
       @-> int
       @-> int
       @-> int
       @-> returning (ptr void))
  ;;

  let dispose = Lib.foreign "LLVMDisposeTargetMachine" (ptr void @-> returning void)

  let create_target_data_layout =
    Lib.foreign "LLVMCreateTargetDataLayout" (ptr void @-> returning (ptr void))
  ;;

  let get_target =
    Lib.foreign "LLVMGetTargetMachineTarget" (ptr void @-> returning (ptr void))
  ;;

  let get_triple =
    Lib.foreign "LLVMGetTargetMachineTriple" (ptr void @-> returning (ptr char))
  ;;

  let emit_to_memory_buffer =
    Lib.foreign
      "LLVMTargetMachineEmitToMemoryBuffer"
      (ptr void
       @-> ptr void
       @-> int
       @-> ptr (ptr char)
       @-> ptr (ptr void)
       @-> returning int)
  ;;
end

module ExecutionEngine = struct
  let link_in_mcjit = Lib.foreign "LLVMLinkInMCJIT" (void @-> returning void)

  let create_execution_engine_for_module =
    Lib.foreign
      "LLVMCreateExecutionEngineForModule"
      (ptr (ptr void) @-> ptr void @-> ptr (ptr char) @-> returning int)
  ;;

  let dispose = Lib.foreign "LLVMDisposeExecutionEngine" (ptr void @-> returning void)

  let get_function_address =
    Lib.foreign "LLVMGetFunctionAddress" (ptr void @-> string @-> returning uint64_t)
  ;;
end
