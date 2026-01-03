open Ctypes

exception Llvm_error of string

let nonnull name ptr =
  if to_voidp ptr = Ctypes.null then raise (Llvm_error (name ^ " returned NULL")) else ptr
;;
