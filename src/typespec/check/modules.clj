(ns typespec.check.modules
  "Ordered source files shared by the checker loader and cache fingerprint.")

;; These files extend typespec.check. Keep definitions before their callers
;; unless the recursive reference has an explicit declare.
(def parts
  [;; Diagnostics and compatibility
   "check/diagnosis/reporting"
   "check/diagnosis/map_keys"
   "check/diagnosis/assignability"

   ;; Local bindings and flow
   "check/flow/locals"
   "check/flow/refinements"
   "check/flow/presence"
   "check/flow/predicates"
   "check/flow/spec_plans"
   "check/flow/conditions"
   "check/flow/destructuring"
   "check/flow/value_shapes"

   ;; Calls and inference
   "check/infer/arguments"
   "check/infer/symbols"
   "check/infer/return_shapes"
   "check/infer/arithmetic"
   "check/infer/return_inference"
   "check/infer/return_projections"
   "check/infer/binding_sources"
   "check/infer/bindings"
   "check/infer/functions"
   "check/infer/invocation"

   ;; JVM interop
   "check/interop/java_types"
   "check/interop/java_methods"
   "check/interop/java_overloads"
   "check/interop/java_calls"

   ;; Special forms and control flow
   "check/forms/special_forms"
   "check/forms/core_forms"
   "check/forms/test_assertions"
   "check/forms/let_loop"
   "check/forms/branches"
   "check/forms/exceptions_threads"

   ;; Collection operations and deferred calls
   "check/collections/lookup"
   "check/collections/get"
   "check/collections/map_updates"
   "check/collections/merge"
   "check/collections/sequences"
   "check/collections/call_plans"
   "check/collections/deferred_returns"
   "check/collections/deferred_calls"
   "check/collections/constructors_apply"
   "check/collections/indexed_access"
   "check/collections/array_access"
   "check/collections/array_construction"
   "check/collections/sequence_bounds"
   "check/collections/partitions"
   "check/collections/sets_concat"
   "check/collections/mapping"
   "check/collections/filtering"
   "check/collections/sorting_zipmap"

   ;; Reduction and state
   "check/reduction/reducers"
   "check/reduction/reduction"
   "check/reduction/reduce_kv"
   "check/reduction/transducer_layouts"
   "check/reduction/transducers"
   "check/reduction/transduce_into"
   "check/reduction/cells"

   ;; Definitions, dispatch and project analysis
   "check/project/definitions"
   "check/project/implementations"
   "check/project/guard_validation"
   "check/project/directives"
   "check/project/expression_inference"
   "check/project/private_inputs"
   "check/project/file_analysis"
   "check/project/preparation"
   "check/project/bodies"
   "check/project/results"])
