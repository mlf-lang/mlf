-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Runtime where

import qualified Bootstrap.Map as M
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The C ABI has at most one result. The second list is empty for void.
data Signature = Signature [LowType] [LowType]

runtimeGlobals :: [String]
runtimeGlobals = ["mlf_nursery_fast", "mlf_nursery_base", "mlf_nursery_span", "mlf_ascii_string_indices", "mlf_static_empty_env"]

-- Keep in declaration order with runtime/mlf_runtime.h. Do not widen C
-- integers here. In particular, mlf_byte and mlf_run are not 64-bit.
runtimeFunctions :: [(String, Signature)]
runtimeFunctions =
  [ ("mlf_require_runtime_v10_abi", Signature [] []),
    ("mlf_register_roots", Signature [LPtr, LPtr] []),
    ("mlf_roots_enter", Signature [LPtr, LI64, LPtr] []),
    ("mlf_roots_leave", Signature [LPtr] []),
    ("mlf_gc_check", Signature [LI64, LPtr] []),
    ("mlf_gc_collect", Signature [] []),
    ("mlf_gc_major_count", Signature [] [LI64]),
    ("mlf_gc_live_bytes", Signature [] [LI64]),
    ("mlf_gc_mapped_bytes", Signature [] [LI64]),
    ("mlf_gc_is_oldgen_active", Signature [] [LI32]),
    ("mlf_gc_total_alloc_bytes", Signature [] [LI64]),
    ("mlf_gc_configured_heap_bytes", Signature [] [LI64]),
    ("mlf_gc_free_space_divisor", Signature [] [LI64]),
    ("mlf_gc_set_max_heap_bytes", Signature [LI64] []),
    ("mlf_completion_alloc", Signature [LI32, LI64] [LPtr]),
    ("mlf_get_byte_line", Signature [] [LGc]),
    ("mlf_new_array", Signature [LI64, LGc, LGc] [LGc]),
    ("mlf_bytes_from_string", Signature [LGc] [LGc]),
    ("mlf_put_bytes", Signature [LGc, LGc, LGc] [LGc]),
    ("mlf_new_int_table", Signature [] [LGc]),
    ("mlf_env_new", Signature [LI64] [LPtr]),
    ("mlf_env_set", Signature [LPtr, LI64, LGc] []),
    ("mlf_env_get", Signature [LPtr, LI64] [LGc]),
    ("mlf_thunk_new", Signature [LPtr, LI64] [LGc]),
    ("mlf_closure_new", Signature [LPtr, LI64] [LGc]),
    ("mlf_thunk", Signature [LPtr, LPtr] [LGc]),
    ("mlf_closure", Signature [LPtr, LPtr] [LGc]),
    ("mlf_closure_multi", Signature [LPtr, LPtr, LPtr] [LGc]),
    ("mlf_apply1", Signature [LGc, LGc] [LGc]),
    ("mlf_apply2", Signature [LGc, LGc, LGc] [LGc]),
    ("mlf_apply3", Signature [LGc, LGc, LGc, LGc] [LGc]),
    ("mlf_apply4", Signature [LGc, LGc, LGc, LGc, LGc] [LGc]),
    ("mlf_native_io", Signature [LPtr, LPtr] [LGc]),
    ("mlf_native_io_value", Signature [LPtr, LPtr] [LGc]),
    ("mlf_peek", Signature [LGc] [LGc]),
    ("mlf_bounds_failure", Signature [] []),
    ("mlf_application", Signature [LGc, LGc] [LGc]),
    ("mlf_hole", Signature [] [LGc]),
    ("mlf_fill", Signature [LGc, LGc] []),
    ("mlf_integer", Signature [LPtr] [LGc]),
    ("mlf_box_int64", Signature [LI64] [LGc]),
    ("mlf_double", Signature [LF64] [LGc]),
    ("mlf_int_to_double", Signature [LGc] [LF64]),
    ("mlf_sin", Signature [LF64] [LF64]),
    ("mlf_cos", Signature [LF64] [LF64]),
    ("mlf_atan2", Signature [LF64, LF64] [LF64]),
    ("mlf_exp", Signature [LF64] [LF64]),
    ("mlf_byte", Signature [LGc] [LI8]),
    ("mlf_boolean", Signature [LI64] [LGc]),
    ("mlf_string", Signature [LPtr, LI64] [LGc]),
    ("mlf_concat_string_list", Signature [LGc] [LGc]),
    ("mlf_pack_string_fields", Signature [LGc] [LGc]),
    ("mlf_string_length", Signature [LGc] [LGc]),
    ("mlf_string_utf8_length", Signature [LGc] [LGc]),
    ("mlf_string_code_at", Signature [LGc, LGc] [LGc]),
    ("mlf_primitive", Signature [LI64] [LGc]),
    ("mlf_constructor", Signature [LI64, LI64] [LGc]),
    ("mlf_constructor1", Signature [LI64, LGc] [LGc]),
    ("mlf_constructor2", Signature [LI64, LGc, LGc] [LGc]),
    ("mlf_constructor_fields", Signature [LI64, LPtr] [LGc]),
    ("mlf_constructor_new", Signature [LI64, LI64] [LGc]),
    ("mlf_force", Signature [LGc] [LGc]),
    ("mlf_add_int", Signature [LGc, LGc] [LGc]),
    ("mlf_sub_int", Signature [LGc, LGc] [LGc]),
    ("mlf_eq_int", Signature [LGc, LGc] [LGc]),
    ("mlf_lt_int", Signature [LGc, LGc] [LGc]),
    ("mlf_truth", Signature [LGc] [LI64]),
    ("mlf_read_int_table", Signature [LGc, LGc] [LGc]),
    ("mlf_write_int_table", Signature [LGc, LGc, LGc] [LGc]),
    ("mlf_add_int_table", Signature [LGc, LGc, LGc] [LGc]),
    ("mlf_execute_st_lazy", Signature [LGc] [LGc]),
    ("mlf_st_new_array", Signature [LGc, LGc] [LGc]),
    ("mlf_st_read_array", Signature [LGc, LGc] [LGc]),
    ("mlf_st_write_array", Signature [LGc, LGc, LGc] [LGc]),
    ("mlf_st_length_array", Signature [LGc] [LGc]),
    ("mlf_st_freeze_array", Signature [LGc] [LGc]),
    ("mlf_prim1", Signature [LI64, LGc] [LGc]),
    ("mlf_prim2", Signature [LI64, LGc, LGc] [LGc]),
    ("mlf_prim3", Signature [LI64, LGc, LGc, LGc] [LGc]),
    ("mlf_io_exec0", Signature [LI64] [LGc]),
    ("mlf_io_exec1", Signature [LI64, LGc] [LGc]),
    ("mlf_io_exec2", Signature [LI64, LGc, LGc] [LGc]),
    ("mlf_io_exec3", Signature [LI64, LGc, LGc, LGc] [LGc]),
    ("mlf_tag", Signature [LGc] [LI64]),
    ("mlf_field", Signature [LGc, LI64] [LGc]),
    ("mlf_match_failure", Signature [] []),
    ("mlf_set_args", Signature [LI32, LPtr] []),
    ("mlf_run", Signature [LGc, LI64] [LI32]),
    ("mlf_constructor_allocate", Signature [LI64, LI64] [LPtr]),
    ("mlf_wb_slot_slow", Signature [LPtr, LPtr, LGc] []),
    ("memcpy", Signature [LPtr, LPtr, LI64] [LPtr]),
    ("memmove", Signature [LPtr, LPtr, LI64] [LPtr]),
    ("memcmp", Signature [LPtr, LPtr, LI64] [LI32]),
    ("memset", Signature [LPtr, LI32, LI64] [LPtr])
  ]

runtimeTable :: Map String Signature
runtimeTable = M.fromList compareString runtimeFunctions

runtimeSignature :: String -> Maybe Signature
runtimeSignature name = M.lookup compareString name runtimeTable

checkedCall :: (String -> Maybe Signature) -> Int -> String -> [LowValue] -> Either String LowInst
checkedCall lookupSignature dest name values =
  case lookupSignature name of
    Nothing -> Left ("unknown native runtime or helper symbol " ++ name)
    Just (Signature args results) ->
      if L.length args == L.length values
        then case results of
          [] -> Right (LCall [] (LSymbol name) (L.zip args values))
          [result] -> Right (LCall [(dest, result)] (LSymbol name) (L.zip args values))
          _ -> Left ("invalid runtime result tuple for " ++ name)
        else Left ("wrong number of arguments for " ++ name ++ ", expected " ++ showInt (L.length args) ++ ", got " ++ showInt (L.length values))

checkedRuntimeCall :: Int -> String -> [LowValue] -> Either String LowInst
checkedRuntimeCall = checkedCall runtimeSignature

-- Use only for calls with compiler-defined names and operand lists.
requireCall :: Either String LowInst -> LowInst
requireCall checked =
  case checked of
    Right inst -> inst
    Left message -> panic message

runtimeCall :: Int -> String -> [LowValue] -> LowInst
runtimeCall dest name values = requireCall (checkedRuntimeCall dest name values)
