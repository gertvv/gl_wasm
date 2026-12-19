import birdie
import gl_wasm/wasm
import gleam/bytes_tree
import gleam/list
import gleam/option.{None, Some}
import gleam/pair
import gleam/result
import gleb128
import gleeunit/should

fn memory_output_stream() {
  wasm.OutputStream(
    stream: bytes_tree.new(),
    write_bytes: fn(bytes_tree, bytes) {
      Ok(bytes_tree.append(to: bytes_tree, suffix: bytes))
    },
    close: fn(s) { Ok(s) },
  )
}

fn i32_const(n: Int) -> wasm.Instruction {
  let assert Ok(int32) = wasm.int32_signed(n)
  wasm.I32Const(int32)
}

fn i64_const(n: Int) -> wasm.Instruction {
  let assert Ok(int64) = wasm.int64_signed(n)
  wasm.I64Const(int64)
}

fn simple_func(params, result, code) {
  let mb = wasm.create_module_builder(None)
  use #(mb, _) <- result.try(wasm.add_type(mb, wasm.Func(None, params, result)))
  use #(mb, fb) <- result.try(wasm.create_function_builder(
    mb,
    wasm.FunctionSignature(0, None, None),
  ))
  list.try_fold(code, fb, wasm.add_instruction)
  |> result.map(fn(fb) { #(mb, fb) })
}

fn simple_finalize(builders: #(wasm.ModuleBuilder, wasm.CodeBuilder)) {
  let #(mb, fb) = builders
  let assert wasm.BuildFunction(function_index:, ..) = wasm.builds(fb)
  wasm.finalize_function(mb, fb)
  |> result.try(wasm.get_function_by_index(_, function_index))
}

fn prepared_func(mb: wasm.ModuleBuilder, params, result, code) {
  use #(mb, tidx) <- result.try(wasm.add_type(
    mb,
    wasm.Func(None, params, result),
  ))
  use #(mb, fb) <- result.try(wasm.create_function_builder(
    mb,
    wasm.FunctionSignature(tidx, None, None),
  ))
  list.try_fold(code, fb, wasm.add_instruction)
  |> result.map(fn(fb) { #(mb, fb) })
}

pub fn return_const_test() {
  simple_func([], [wasm.I64], [i64_const(42), wasm.End])
  |> result.try(simple_finalize)
  |> should.equal(
    Ok(wasm.FunctionImplementation(0, None, [], [], [i64_const(42), wasm.End])),
  )
}

pub fn finalize_incomplete_function_test() {
  simple_func([], [wasm.I64], [i64_const(42)])
  |> result.try(simple_finalize)
  |> should.equal(Error("Function incomplete"))
}

pub fn missing_return_value_test() {
  simple_func([], [wasm.I64], [wasm.End])
  |> result.try(simple_finalize)
  |> should.equal(Error("Too few values on the stack"))
}

pub fn incorrect_return_value_test() {
  simple_func([], [wasm.F64], [i64_const(42), wasm.End])
  |> should.equal(Error("Expected f64 at height 0 but got i64"))
}

pub fn too_many_return_values_test() {
  simple_func([], [wasm.I64], [i64_const(42), i64_const(42), wasm.End])
  |> result.try(simple_finalize)
  |> should.equal(Error("Too many values on the stack"))
}

pub fn i64_add_test() {
  let code = [i64_const(41), i64_const(1), wasm.I64Add, wasm.End]
  let assert Ok(def) =
    simple_func([], [wasm.I64], code)
    |> result.try(simple_finalize)
  wasm.function_to_string(def)
  |> birdie.snap(title: "func adding two i64 constants")
}

pub fn i64_add_missing_arg_test() {
  simple_func([], [wasm.I64], [i64_const(1), wasm.I64Add, wasm.End])
  |> result.try(simple_finalize)
  |> should.equal(Error("Too few values on the stack"))
}

pub fn i64_add_incorrect_arg_test() {
  simple_func([], [wasm.I64], [
    i32_const(41),
    i64_const(1),
    wasm.I64Add,
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.equal(Error("Expected i64 at height 0 but got i32"))
}

pub fn block_empty_test() {
  let code = [wasm.Block(wasm.BlockEmpty), wasm.End, wasm.End]
  simple_func([], [], code)
  |> result.try(simple_finalize)
  |> should.equal(Ok(wasm.FunctionImplementation(0, None, [], [], code)))
}

pub fn block_too_many_values_test() {
  simple_func([], [wasm.I64], [
    wasm.Block(wasm.BlockEmpty),
    i32_const(42),
    wasm.End,
  ])
  |> should.equal(Error("Too many values on the stack"))
}

pub fn block_result_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    i64_const(42),
    wasm.End,
    wasm.End,
  ]
  simple_func([], [wasm.I64], code)
  |> result.try(simple_finalize)
  |> should.equal(Ok(wasm.FunctionImplementation(0, None, [], [], code)))
}

pub fn block_missing_result_test() {
  simple_func([], [wasm.I64], [wasm.Block(wasm.BlockValue(wasm.I64)), wasm.End])
  |> should.equal(Error("Too few values on the stack"))
}

pub fn local_get_test() {
  simple_func([wasm.I64], [wasm.I64], [wasm.LocalGet(0), wasm.End])
  |> result.try(simple_finalize)
  |> should.equal(
    Ok(
      wasm.FunctionImplementation(0, None, [None], [], [
        wasm.LocalGet(0),
        wasm.End,
      ]),
    ),
  )
}

pub fn local_get_oob_test() {
  simple_func([wasm.I64], [wasm.I64], [wasm.LocalGet(1)])
  |> result.try(simple_finalize)
  |> should.equal(Error("Local index 1 does not exist"))
}

pub fn local_get_incorrect_type_test() {
  simple_func([wasm.I32], [wasm.I64], [wasm.LocalGet(0), wasm.End])
  |> result.try(simple_finalize)
  |> should.equal(Error("Expected i64 at height 0 but got i32"))
}

pub fn local_set_test() {
  simple_func([wasm.I64], [], [i64_const(42), wasm.LocalSet(0), wasm.End])
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn branch_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    wasm.Block(wasm.BlockEmpty),
    i64_const(42),
    wasm.Branch(1),
    wasm.End,
    i64_const(42),
    wasm.End,
    wasm.End,
  ]
  simple_func([], [wasm.I64], code)
  |> result.try(simple_finalize)
  |> should.equal(Ok(wasm.FunctionImplementation(0, None, [], [], code)))
}

pub fn branch_if_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    wasm.Block(wasm.BlockEmpty),
    i64_const(42),
    wasm.LocalGet(0),
    wasm.BranchIf(1),
    wasm.Drop,
    wasm.End,
    i64_const(0),
    wasm.End,
    wasm.End,
  ]
  simple_func([wasm.I32], [wasm.I64], code)
  |> result.try(simple_finalize)
  |> should.equal(Ok(wasm.FunctionImplementation(0, None, [None], [], code)))
}

pub fn branch_on_cast_test() {
  let mb = wasm.create_module_builder(None)
  use #(mb, s_idx) <- result.try(wasm.add_type(mb, wasm.Struct(None, [])))
  use #(mb, f_idx) <- result.try(wasm.add_type(
    mb,
    wasm.Func(None, [], [wasm.Ref(wasm.Nullable(wasm.HeapStruct))]),
  ))
  use #(mb, fb) <- result.try(wasm.create_function_builder(
    mb,
    wasm.FunctionSignature(f_idx, None, None),
  ))
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.RefNull(wasm.HeapStruct),
        wasm.BranchOnCast(
          0,
          wasm.Nullable(wasm.HeapStruct),
          wasm.NonNull(wasm.HeapType(s_idx)),
        ),
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_) = wasm.finalize_function(mb, fb)
}

pub fn operands_outside_frame_test() {
  simple_func([], [wasm.I64], [
    i64_const(41),
    i64_const(1),
    wasm.Block(wasm.BlockEmpty),
    wasm.I64Add,
  ])
  |> should.equal(Error("Too few values on the stack"))
}

pub fn if_else_test() {
  let code = [
    wasm.LocalGet(0),
    wasm.If(wasm.BlockValue(wasm.I64)),
    i64_const(42),
    wasm.Else,
    i64_const(0),
    wasm.End,
    wasm.End,
  ]
  let assert Ok(def) =
    simple_func([wasm.I32], [wasm.I64], code)
    |> result.try(simple_finalize)
  wasm.function_to_string(def) |> birdie.snap(title: "func with  typed if/else")
}

pub fn if_implicit_else_with_result_test() {
  simple_func([wasm.I32], [wasm.I64], [
    wasm.LocalGet(0),
    wasm.If(wasm.BlockValue(wasm.I64)),
    i64_const(42),
    wasm.End,
  ])
  |> should.equal(Error("Too few values on the stack"))
}

pub fn if_implicit_else_without_result_test() {
  simple_func([wasm.I32], [wasm.I64], [
    wasm.LocalGet(0),
    wasm.If(wasm.BlockEmpty),
    i64_const(42),
    wasm.Drop,
    wasm.End,
  ])
  |> should.be_ok
}

pub fn else_incorrect_type_test() {
  simple_func([wasm.I32], [wasm.I64], [
    wasm.LocalGet(0),
    wasm.If(wasm.BlockValue(wasm.I64)),
    i64_const(42),
    wasm.Else,
    i32_const(0),
    wasm.End,
  ])
  |> should.equal(Error("Expected i64 at height 0 but got i32"))
}

pub fn if_must_produce_result_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    wasm.LocalGet(0),
    wasm.I64EqZ,
    wasm.If(wasm.BlockEmpty),
    i64_const(42),
    wasm.Else,
  ]
  simple_func([wasm.I64], [wasm.I64], code)
  |> should.equal(Error("Too many values on the stack"))
}

pub fn block_requires_explicit_unreachable_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    wasm.LocalGet(0),
    wasm.I64EqZ,
    wasm.If(wasm.BlockEmpty),
    i64_const(42),
    wasm.Branch(1),
    wasm.Else,
    i64_const(42),
    wasm.Branch(1),
    wasm.End,
    wasm.End,
  ]
  simple_func([wasm.I64], [wasm.I64], code)
  |> should.equal(Error("Too few values on the stack"))
}

pub fn block_with_unreachable_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    wasm.LocalGet(0),
    wasm.I64EqZ,
    wasm.If(wasm.BlockEmpty),
    i64_const(42),
    wasm.Branch(1),
    wasm.Else,
    i64_const(42),
    wasm.Branch(1),
    wasm.End,
    wasm.Unreachable,
    wasm.End,
    wasm.End,
  ]
  simple_func([wasm.I64], [wasm.I64], code)
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn block_with_unreachable_2_test() {
  let code = [
    wasm.Block(wasm.BlockValue(wasm.I64)),
    wasm.LocalGet(0),
    wasm.I64EqZ,
    wasm.If(wasm.BlockValue(wasm.I64)),
    i64_const(42),
    wasm.Branch(1),
    wasm.Else,
    i64_const(42),
    wasm.Branch(1),
    wasm.End,
    wasm.Unreachable,
    wasm.End,
    wasm.End,
  ]
  simple_func([wasm.I64], [wasm.I64], code)
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn instr_after_unreachable_test() {
  let code = [
    wasm.Block(wasm.BlockEmpty),
    wasm.Unreachable,
    wasm.I32Add,
    wasm.Drop,
    wasm.Drop,
    wasm.End,
    wasm.End,
  ]
  simple_func([], [], code)
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn unexpected_type_after_unreachable_test() {
  let assert Ok(one) = wasm.int64_signed(1)
  let code = [
    wasm.Block(wasm.BlockEmpty),
    wasm.Unreachable,
    wasm.I64Const(one),
    wasm.I32Add,
    wasm.End,
    wasm.End,
  ]
  simple_func([], [], code)
  |> result.try(simple_finalize)
  |> should.equal(Error("Expected i32 at height 0 but got i64"))
}

pub fn multiple_result_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(one) = wasm.int64_signed(1)
  let assert Ok(#(_mb, _fb)) =
    simple_func([], [wasm.I32, wasm.I64], [
      wasm.I32Const(zero),
      wasm.I64Const(one),
      wasm.End,
    ])
}

pub fn block_multiple_result_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(one) = wasm.int64_signed(1)
  let assert Ok(#(_mb, _fb)) =
    simple_func([], [wasm.I32, wasm.I64], [
      wasm.Block(wasm.BlockTypeUse(0)),
      wasm.I32Const(zero),
      wasm.I64Const(one),
      wasm.End,
      wasm.End,
    ])
}

pub fn multiple_result_return_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(one) = wasm.int64_signed(1)
  let assert Ok(#(_mb, _fb)) =
    simple_func([], [wasm.I32, wasm.I64], [
      wasm.I32Const(zero),
      wasm.I64Const(one),
      wasm.Return,
      wasm.End,
    ])
}

pub fn multiple_result_branch_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(one) = wasm.int64_signed(1)
  let assert Ok(#(_mb, _fb)) =
    simple_func([], [wasm.I32, wasm.I64], [
      wasm.I32Const(zero),
      wasm.I64Const(one),
      wasm.Branch(0),
      wasm.End,
    ])
}

pub fn block_result_select_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(#(_mb, _fb)) =
    simple_func([], [wasm.I32], [
      wasm.Block(wasm.BlockValue(wasm.I32)),
      wasm.I32Const(zero),
      wasm.End,
      wasm.I32Const(zero),
      wasm.I32Const(zero),
      wasm.Select([]),
      wasm.End,
    ])
}

pub fn block_param_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(#(_mb, _fb)) =
    simple_func([wasm.I32], [wasm.I32], [
      wasm.I32Const(zero),
      wasm.Block(wasm.BlockTypeUse(0)),
      wasm.I32Const(zero),
      wasm.I32Add,
      wasm.End,
      wasm.End,
    ])
}

pub fn block_multi_param_test() {
  let assert Ok(#(_mb, _fb)) =
    simple_func([wasm.I32, wasm.I64], [wasm.I32, wasm.I64], [
      wasm.LocalGet(0),
      wasm.LocalGet(1),
      wasm.Block(wasm.BlockTypeUse(0)),
      wasm.End,
      wasm.End,
    ])
}

pub fn branch_and_select_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(#(_mb, _fb)) =
    simple_func([wasm.I32, wasm.I32], [wasm.I32], [
      wasm.Block(wasm.BlockValue(wasm.I32)),
      wasm.I32Const(zero),
      wasm.Branch(0),
      wasm.LocalGet(0),
      wasm.LocalGet(1),
      wasm.Select([]),
      wasm.End,
    ])
}

pub fn add_local_test() {
  let assert Ok(#(_mb, fb)) =
    simple_func([wasm.I64], [wasm.I64], [wasm.LocalGet(0)])
  let assert Ok(#(fb, 1)) = wasm.add_local(fb, wasm.I64, None)
  wasm.add_instruction(fb, wasm.LocalSet(1))
  |> should.be_ok
}

pub fn add_global_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Mutable, wasm.I64)
  let assert Ok(gb) = wasm.add_instruction(gb, i64_const(12))
  let assert Ok(gb) = wasm.add_instruction(gb, wasm.End)
  let assert Ok(mb) = wasm.finalize_global(mb, gb)
  prepared_func(mb, [], [], [wasm.GlobalGet(0)])
  |> should.be_ok
}

pub fn add_global_non_const_expr_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Mutable, wasm.I64)
  let assert Ok(gb) = wasm.add_instruction(gb, i64_const(12))
  let assert Ok(gb) = wasm.add_instruction(gb, i64_const(12))
  wasm.add_instruction(gb, wasm.I64DivU)
  |> should.equal(Error("Only constant expressions are allowed in initializers"))
}

pub fn add_and_init_memory_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let assert Ok(four) = wasm.int32_unsigned(4)
  let mb = wasm.create_module_builder(None)
  let assert Ok(mb) =
    wasm.add_memory(mb, wasm.Address32, wasm.Limits(1, Some(64)))
  let assert Ok(mb) = wasm.add_passive_data(mb, <<0x00, 0x01, 0x02, 0x03>>)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  list.try_fold(
    [
      wasm.I32Const(zero),
      wasm.I32Const(zero),
      wasm.I32Const(four),
      wasm.MemoryInit(0, 0),
      wasm.End,
    ],
    fb,
    wasm.add_instruction,
  )
  |> result.try(wasm.finalize_function(mb, _))
  |> should.be_ok
}

pub fn can_create_multiple_memories_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(mb) =
    wasm.add_memory(mb, wasm.Address32, wasm.Limits(1, Some(64)))

  let assert Ok(mb) = wasm.add_memory(mb, wasm.Address32, wasm.Limits(1, None))

  let assert Ok(_mb) =
    wasm.import_memory(
      mb,
      wasm.Address32,
      wasm.Limits(1, None),
      wasm.ImportSource("host", "mem"),
    )
}

pub fn can_not_reference_undefined_data_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let assert Ok(four) = wasm.int32_unsigned(4)
  let mb = wasm.create_module_builder(None)
  let assert Ok(mb) =
    wasm.add_memory(mb, wasm.Address32, wasm.Limits(1, Some(64)))
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(_, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  list.try_fold(
    [
      wasm.I32Const(zero),
      wasm.I32Const(zero),
      wasm.I32Const(four),
      wasm.MemoryInit(0, 0),
    ],
    fb,
    wasm.add_instruction,
  )
  |> should.equal(Error("Data index 0 does not exist"))
}

pub fn return_null_struct_ref_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  let struct_ref = wasm.Ref(wasm.Nullable(wasm.HeapType(0)))
  prepared_func(mb, [], [struct_ref], [
    wasm.RefNull(wasm.HeapType(0)),
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn return_incorrect_nullability_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  let ref_nullable = wasm.Ref(wasm.Nullable(wasm.HeapType(0)))
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [ref_nullable], [ref_non_null], [wasm.LocalGet(0), wasm.End])
  |> should.equal(Error("Expected (ref 0) at height 0 but got (ref null 0)"))
}

pub fn ref_as_non_null_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  let ref_nullable = wasm.Ref(wasm.Nullable(wasm.HeapType(0)))
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [ref_nullable], [ref_non_null], [
    wasm.LocalGet(0),
    wasm.RefAsNonNull,
    wasm.End,
  ])
  |> should.be_ok
}

pub fn struct_new_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [
        wasm.ValueType(None, wasm.Immutable, wasm.I32),
        wasm.ValueType(None, wasm.Immutable, wasm.I64),
      ]),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [], [ref_non_null], [
    i32_const(1),
    i64_const(2),
    wasm.StructNew(0),
    wasm.End,
  ])
  |> should.be_ok
}

pub fn struct_subtype_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_sub_type_group(mb, [
      wasm.SubOpen([], wasm.Struct(None, [])),
      wasm.SubFinal(
        [0],
        wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I32)]),
      ),
    ])
  let ref_non_null_0 = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [], [ref_non_null_0], [
    i32_const(1),
    wasm.StructNew(1),
    wasm.End,
  ])
  |> should.be_ok
}

pub fn struct_new_default_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [
        wasm.ValueType(None, wasm.Immutable, wasm.I32),
        wasm.ValueType(
          None,
          wasm.Immutable,
          wasm.Ref(wasm.Nullable(wasm.HeapAny)),
        ),
      ]),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [], [ref_non_null], [wasm.StructNewDefault(0), wasm.End])
  |> should.be_ok
}

pub fn struct_new_non_defaultable_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [
        wasm.ValueType(None, wasm.Immutable, wasm.I32),
        wasm.ValueType(
          None,
          wasm.Immutable,
          wasm.Ref(wasm.NonNull(wasm.HeapAny)),
        ),
      ]),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [], [ref_non_null], [wasm.StructNewDefault(0)])
  |> should.equal(Error("Struct type $0 has non-defaultable fields"))
}

pub fn struct_new_with_subtype_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [
        wasm.ValueType(
          None,
          wasm.Immutable,
          wasm.Ref(wasm.NonNull(wasm.HeapAny)),
        ),
      ]),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(1)))
  prepared_func(mb, [], [ref_non_null], [
    wasm.StructNewDefault(0),
    wasm.StructNew(1),
    wasm.End,
  ])
  |> should.be_ok
}

pub fn struct_get_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  let ref_nullable = wasm.Ref(wasm.Nullable(wasm.HeapType(0)))
  prepared_func(mb, [ref_nullable], [wasm.I64], [
    wasm.LocalGet(0),
    wasm.StructGet(0, 0),
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn struct_get_non_struct_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  prepared_func(mb, [wasm.I64], [wasm.I64], [
    wasm.LocalGet(0),
    wasm.StructGet(0, 0),
  ])
  |> should.equal(Error("Expected (ref null 0) at height 0 but got i64"))
}

pub fn struct_set_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Mutable, wasm.I64)]),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [ref_non_null], [], [
    wasm.LocalGet(0),
    i64_const(42),
    wasm.StructSet(0, 0),
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn struct_set_immutable_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I64)]),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [ref_non_null], [], [
    wasm.LocalGet(0),
    i64_const(42),
    wasm.StructSet(0, 0),
  ])
  |> should.equal(Error("struct.set on immutable field"))
}

pub fn array_new_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.ValueType(None, wasm.Mutable, wasm.I64)),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [wasm.I64, wasm.I32], [ref_non_null], [
    wasm.LocalGet(0),
    wasm.LocalGet(1),
    wasm.ArrayNew(0),
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.be_ok
}

pub fn array_new_incorrect_type_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.ValueType(None, wasm.Mutable, wasm.F64)),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [wasm.I64, wasm.I32], [ref_non_null], [
    wasm.LocalGet(0),
    wasm.LocalGet(1),
    wasm.ArrayNew(0),
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.equal(Error("Expected f64 at height 0 but got i64"))
}

pub fn array_new_incorrect_size_type_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.ValueType(None, wasm.Mutable, wasm.I64)),
    )
  let ref_non_null = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  prepared_func(mb, [wasm.I64, wasm.F32], [ref_non_null], [
    wasm.LocalGet(0),
    wasm.LocalGet(1),
    wasm.ArrayNew(0),
    wasm.End,
  ])
  |> result.try(simple_finalize)
  |> should.equal(Error("Expected i32 at height 1 but got f32"))
}

// WASM testsuite/array_copy.wast #1
pub fn array_copy_to_immutable_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, am)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.PackedType(None, wasm.Mutable, wasm.I8)),
    )
  let assert Ok(#(mb, ai)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.PackedType(None, wasm.Immutable, wasm.I8)),
    )
  let ram = wasm.Ref(wasm.NonNull(wasm.HeapType(am)))
  let rai = wasm.Ref(wasm.NonNull(wasm.HeapType(ai)))
  let assert Ok(zero) = wasm.int32_unsigned(0)
  prepared_func(mb, [rai, ram], [], [
    wasm.LocalGet(0),
    wasm.I32Const(zero),
    wasm.LocalGet(1),
    wasm.I32Const(zero),
    wasm.I32Const(zero),
    wasm.ArrayCopy(ai, am),
    wasm.End,
  ])
  |> should.equal(Error("array.copy on an immutable array"))
}

// WASM testsuite/array_copy.wast #2
pub fn array_copy_incompatible_packed_types_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, am)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.PackedType(None, wasm.Mutable, wasm.I8)),
    )
  let assert Ok(#(mb, ai)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.PackedType(None, wasm.Immutable, wasm.I16)),
    )
  let ram = wasm.Ref(wasm.NonNull(wasm.HeapType(am)))
  let rai = wasm.Ref(wasm.NonNull(wasm.HeapType(ai)))
  let assert Ok(zero) = wasm.int32_unsigned(0)
  prepared_func(mb, [ram, rai], [], [
    wasm.LocalGet(0),
    wasm.I32Const(zero),
    wasm.LocalGet(1),
    wasm.I32Const(zero),
    wasm.I32Const(zero),
    wasm.ArrayCopy(am, ai),
    wasm.End,
  ])
  |> should.equal(Error("Mismatched storage types: i8 vs i16"))
}

// WASM testsuite/array_copy.wast #3
pub fn array_copy_incompatible_types_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, ap)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.PackedType(None, wasm.Mutable, wasm.I8)),
    )
  let rap = wasm.Ref(wasm.NonNull(wasm.HeapType(ap)))
  let assert Ok(#(mb, av)) =
    wasm.add_type(mb, wasm.Array(None, wasm.ValueType(None, wasm.Mutable, rap)))
  let rav = wasm.Ref(wasm.NonNull(wasm.HeapType(av)))
  let assert Ok(zero) = wasm.int32_unsigned(0)
  prepared_func(mb, [rap, rav], [], [
    wasm.LocalGet(0),
    wasm.I32Const(zero),
    wasm.LocalGet(1),
    wasm.I32Const(zero),
    wasm.I32Const(zero),
    wasm.ArrayCopy(ap, av),
    wasm.End,
  ])
  |> should.equal(Error("Mismatched storage types: packed type vs value type"))
}

// WASM testsuite/array_copy.wast #4
pub fn array_copy_incompatible_ref_types_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, ap)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.PackedType(None, wasm.Mutable, wasm.I8)),
    )
  let rap = wasm.Ref(wasm.NonNull(wasm.HeapType(ap)))
  let assert Ok(#(mb, av1)) =
    wasm.add_type(mb, wasm.Array(None, wasm.ValueType(None, wasm.Mutable, rap)))
  let rav1 = wasm.Ref(wasm.NonNull(wasm.HeapType(av1)))
  let assert Ok(#(mb, av2)) =
    wasm.add_type(
      mb,
      wasm.Array(None, wasm.ValueType(None, wasm.Mutable, rav1)),
    )
  let rav2 = wasm.Ref(wasm.NonNull(wasm.HeapType(av2)))
  let assert Ok(zero) = wasm.int32_unsigned(0)
  prepared_func(mb, [rav1, rav2], [], [
    wasm.LocalGet(0),
    wasm.I32Const(zero),
    wasm.LocalGet(1),
    wasm.I32Const(zero),
    wasm.I32Const(zero),
    wasm.ArrayCopy(av1, av2),
    wasm.End,
  ])
  |> should.equal(Error(
    "Mismatched defined types (array (mut i8)) vs (array (mut (ref 0)))",
  ))
}

pub fn func_call_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I64, wasm.F64], [wasm.F64]))
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(#(mb, fb)) =
    prepared_func(mb, [], [wasm.F64], [
      i64_const(42),
      wasm.F64Const(wasm.Finite(3.14)),
      wasm.Call(0),
      wasm.End,
    ])
  wasm.finalize_function(mb, fb)
  |> should.be_ok
}

pub fn func_call_ref_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I64, wasm.F64], [wasm.F64]))
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(#(mb, fb)) =
    prepared_func(mb, [wasm.Ref(wasm.NonNull(wasm.HeapType(0)))], [wasm.F64], [
      i64_const(42),
      wasm.F64Const(wasm.Finite(3.14)),
      wasm.LocalGet(0),
      wasm.CallRef(0),
      wasm.End,
    ])
  wasm.finalize_function(mb, fb)
  |> should.be_ok
}

pub fn import_function_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I64, wasm.F64], [wasm.F64]))
  let from = wasm.ImportSource("some_module", "some_function")
  let assert Ok(mb) = wasm.import_function(mb, 0, None, from)
  wasm.get_function_by_index(mb, 0)
  |> should.equal(Ok(wasm.FunctionImport(type_index: 0, name: None, from:)))
}

pub fn import_non_function_type_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(
      mb,
      wasm.Struct(None, [
        wasm.ValueType(None, wasm.Immutable, wasm.I64),
        wasm.ValueType(None, wasm.Immutable, wasm.F64),
      ]),
    )
  let from = wasm.ImportSource("some_module", "some_function")
  wasm.import_function(mb, 0, None, from)
  |> should.equal(Error("Type $0 is not a func"))
}

pub fn add_type_refer_undefined_type_test() {
  let mb = wasm.create_module_builder(None)
  wasm.add_type(
    mb,
    wasm.Struct(None, [
      wasm.ValueType(
        None,
        wasm.Immutable,
        wasm.Ref(wasm.NonNull(wasm.HeapType(1))),
      ),
    ]),
  )
  |> should.equal(Error("Type $1 not defined"))
}

pub fn add_type_group_refer_sibling_test() {
  let mb = wasm.create_module_builder(None)
  wasm.add_type_group(mb, [
    wasm.Struct(None, [
      wasm.ValueType(
        None,
        wasm.Immutable,
        wasm.Ref(wasm.NonNull(wasm.HeapType(1))),
      ),
    ]),
    wasm.Func(None, [wasm.I64], [wasm.I64]),
  ])
  |> should.be_ok
}

// WASM testsuite/table_set.wast #1
pub fn table_set_missing_args_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(10, None),
      wasm.HeapExtern,
    )
  prepared_func(mb, [], [], [
    wasm.TableSet(0),
    wasm.End,
  ])
  |> should.equal(Error("Too few values on the stack"))
}

// WASM testsuite/table_set.wast #5
pub fn table_set_extern_vs_func_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(10, None),
      wasm.HeapFunc,
    )
  let assert Ok(one) = wasm.int32_unsigned(1)
  prepared_func(mb, [wasm.Ref(wasm.NonNull(wasm.HeapExtern))], [], [
    wasm.I32Const(one),
    wasm.LocalGet(0),
    wasm.TableSet(0),
    wasm.End,
  ])
  |> should.equal(Error(
    "Expected (ref null func) at height 1 but got (ref extern)",
  ))
}

// WASM testsuite/table_get.wast #5
pub fn table_get_extern_vs_func_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(1, None),
      wasm.HeapFunc,
    )
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(1, None),
      wasm.HeapExtern,
    )
  let assert Ok(zero) = wasm.int32_unsigned(0)
  prepared_func(mb, [], [wasm.Ref(wasm.NonNull(wasm.HeapFunc))], [
    wasm.I32Const(zero),
    wasm.TableGet(1),
    wasm.End,
  ])
  |> should.equal(Error(
    "Expected (ref func) at height 0 but got (ref null extern)",
  ))
}

pub fn elem_func_test() {
  let assert Ok(two) = wasm.int32_unsigned(2)
  // Setup
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, 0)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(30, Some(30)),
      wasm.HeapFunc,
    )
  let assert Ok(mb) =
    wasm.import_function(mb, 0, None, wasm.ImportSource("mod", "f0"))
  let assert Ok(mb) =
    wasm.import_function(mb, 0, None, wasm.ImportSource("mod", "f1"))
  let assert Ok(mb) =
    wasm.import_function(mb, 0, None, wasm.ImportSource("mod", "f2"))
  let assert Ok(mb) =
    wasm.import_function(mb, 0, None, wasm.ImportSource("mod", "f3"))
  let assert Ok(mb) =
    wasm.import_function(mb, 0, None, wasm.ImportSource("mod", "f4"))
  // By function indices
  let assert Ok(ob) =
    wasm.create_active_element_offset_builder_by_indices(
      mb,
      wasm.NonNull(wasm.HeapFunc),
      0,
      [3, 1, 4, 1],
    )
  let assert Ok(ob) =
    list.try_fold([wasm.I32Const(two), wasm.End], ob, wasm.add_instruction)
  let assert Ok(mb) = wasm.finalize_active_element_offset_by_indices(mb, ob)
  // Using expressions
  let assert Ok(ob) =
    wasm.create_active_element_offset_builder_for_element_builder(
      mb,
      wasm.NonNull(wasm.HeapFunc),
      0,
    )
  let assert Ok(ob) =
    list.try_fold([wasm.I32Const(two), wasm.End], ob, wasm.add_instruction)
  let assert Ok(eb) =
    wasm.finalize_active_element_offset_for_element_builder(ob)
  let assert Ok(ib) = wasm.create_element_initializer_builder(eb)
  let assert Ok(ib) =
    list.try_fold([wasm.RefFunc(0), wasm.End], ib, wasm.add_instruction)
  let assert Ok(eb) = wasm.finalize_element_initializer(eb, ib)
  let assert Ok(_mb) = wasm.finalize_element(mb, eb)
}

pub fn table_elem_by_indices_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, 0)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(mb) =
    wasm.import_function(mb, 0, None, wasm.ImportSource("mod", "f"))
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(30, Some(30)),
      wasm.HeapType(0),
    )
  let assert Ok(_ob) =
    wasm.create_active_element_offset_builder_by_indices(
      mb,
      wasm.NonNull(wasm.HeapType(0)),
      0,
      [0],
    )
}

// WASM testsuite/type-equivalence.wast #1
pub fn type_equiv_simple_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, t1_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.F32, wasm.F32], [wasm.F32]))
  let assert Ok(#(mb, t2_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.F32, wasm.F32], [wasm.F32]))
  let t1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(t1_idx)))
  let t2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(t2_idx)))
  let assert Ok(#(mb, t3_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t1_ref], []))
  let assert Ok(#(mb, t4_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t2_ref], []))
  let assert Ok(#(mb, [fb1, fb2])) =
    wasm.create_function_builders(mb, [
      wasm.FunctionSignature(t3_idx, None, None),
      wasm.FunctionSignature(t4_idx, None, None),
    ])
  let assert Ok(fb1) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(1),
        wasm.End,
      ],
      fb1,
      wasm.add_instruction,
    )
  let assert Ok(fb2) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(0),
        wasm.End,
      ],
      fb2,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb2)
  let assert Ok(_mb) = wasm.finalize_function(mb, fb1)
}

// WASM testsuite/type-equivalence.wast #2
pub fn type_equiv_indirect_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, s0_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32], [wasm.F32]))
  let s0_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(s0_idx)))
  let assert Ok(#(mb, s1_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32, s0_ref], [s0_ref]))
  let s1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(s1_idx)))
  let assert Ok(#(mb, s2_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32, s0_ref], [s0_ref]))
  let s2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(s2_idx)))
  let assert Ok(#(mb, t1_idx)) =
    wasm.add_type(mb, wasm.Func(None, [s1_ref], [s2_ref]))
  let assert Ok(#(mb, t2_idx)) =
    wasm.add_type(mb, wasm.Func(None, [s2_ref], [s1_ref]))
  let assert Ok(#(mb, [fb1, fb2])) =
    wasm.create_function_builders(mb, [
      wasm.FunctionSignature(t1_idx, None, None),
      wasm.FunctionSignature(t2_idx, None, None),
    ])
  let assert Ok(fb1) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(1),
        wasm.End,
      ],
      fb1,
      wasm.add_instruction,
    )
  let assert Ok(fb2) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(0),
        wasm.End,
      ],
      fb2,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb2)
  let assert Ok(_mb) = wasm.finalize_function(mb, fb1)
}

// WASM testsuite/type-equivalence.wast #3 (& #4)
pub fn type_equiv_recursive_test() {
  let mb = wasm.create_module_builder(None)
  let t1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, 0)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32, t1_ref], []))
  let t2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(1)))
  let assert Ok(#(mb, 1)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32, t2_ref], []))
  let assert Ok(#(mb, t3_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t1_ref], []))
  let assert Ok(#(mb, t4_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t2_ref], []))
  let assert Ok(#(mb, [fb1, fb2])) =
    wasm.create_function_builders(mb, [
      wasm.FunctionSignature(t3_idx, None, None),
      wasm.FunctionSignature(t4_idx, None, None),
    ])
  let assert Ok(fb1) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(1),
        wasm.End,
      ],
      fb1,
      wasm.add_instruction,
    )
  let assert Ok(fb2) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(0),
        wasm.End,
      ],
      fb2,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb2)
  let assert Ok(_mb) = wasm.finalize_function(mb, fb1)
}

// WASM testsuite/type-equivalence.wast #5
pub fn type_equiv_isomorphic_recursive_test() {
  let mb = wasm.create_module_builder(None)
  let t0_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let t1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(1)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [wasm.I32, t1_ref], []),
      wasm.Func(None, [wasm.I32, t0_ref], []),
    ])
  let t2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(2)))
  let t3_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(3)))
  let assert Ok(#(mb, [2, 3])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [wasm.I32, t3_ref], []),
      wasm.Func(None, [wasm.I32, t2_ref], []),
    ])
  let assert Ok(#(mb, ft0_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t0_ref], []))
  let assert Ok(#(mb, ft1_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t1_ref], []))
  let assert Ok(#(mb, ft2_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t2_ref], []))
  let assert Ok(#(mb, ft3_idx)) =
    wasm.add_type(mb, wasm.Func(None, [t3_ref], []))
  let assert Ok(#(mb, [fb0, fb1, fb2, fb3])) =
    wasm.create_function_builders(mb, [
      wasm.FunctionSignature(ft0_idx, None, None),
      wasm.FunctionSignature(ft1_idx, None, None),
      wasm.FunctionSignature(ft2_idx, None, None),
      wasm.FunctionSignature(ft3_idx, None, None),
    ])
  let assert Ok(fb0) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(2),
        wasm.End,
      ],
      fb0,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb0)
  let assert Ok(fb1) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(3),
        wasm.End,
      ],
      fb1,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb1)
  let assert Ok(fb2) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(0),
        wasm.End,
      ],
      fb2,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb2)
  let assert Ok(fb3) =
    list.try_fold(
      [
        wasm.LocalGet(0),
        wasm.Call(1),
        wasm.End,
      ],
      fb3,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb3)
}

// WASM testsuite/type-canon.wast #1
pub fn type_canon_a_test() {
  let mb = wasm.create_module_builder(None)
  let t1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let t2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(1)))
  let t3_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(2)))
  let assert Ok(#(_mb, [0, 1, 2])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [wasm.I32, t3_ref], []),
      wasm.Func(None, [wasm.I32, t1_ref], []),
      wasm.Func(None, [wasm.I32, t2_ref], []),
    ])
}

// WASM testsuite/type-canon.wast #2
pub fn type_canon_b_test() {
  let mb = wasm.create_module_builder(None)
  let t0_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let t1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(1)))
  let t2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(2)))
  let t3_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(3)))
  let t4_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(4)))
  let assert Ok(#(_mb, [0, 1, 2, 3, 4])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [wasm.I32, t2_ref, t3_ref], []),
      wasm.Func(None, [wasm.I32, t0_ref, wasm.I32, t4_ref], []),
      wasm.Func(None, [wasm.I32, t2_ref, t1_ref], []),
      wasm.Func(None, [wasm.I32, t2_ref, wasm.I32, t4_ref], []),
      wasm.Func(None, [t0_ref, t2_ref], []),
    ])
}

// WASM testsuite/type-rec.wast #1
pub fn type_rec_a_test() {
  let mb = wasm.create_module_builder(None)
  let t0_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let t1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(1)))
  let t2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(2)))
  let assert Ok(#(mb, 0)) =
    wasm.add_type(mb, wasm.Func(None, [t0_ref], [t0_ref]))
  let assert Ok(#(_mb, [1, 2])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [t2_ref], []),
      wasm.Func(None, [], [t1_ref]),
    ])
}

// WASM testsuite/type-rec.wast #4
pub fn type_rec_implicit_function_types_a_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, [ft_idx, 1])) =
    wasm.add_type_group(mb, [wasm.Func(None, [], []), wasm.Struct(None, [])])
  let ft_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(ft_idx)))
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(ft_idx, None, None))
  let f_idx = 0
  let assert Ok(#(mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft_ref)
  let assert Ok(gb) =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
  let assert Ok(_mb) = wasm.finalize_global(mb, gb)
}

// WASM testsuite/type-rec.wast #5
pub fn type_rec_implicit_function_types_b_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, [ft_idx])) =
    wasm.add_type_group(mb, [wasm.Func(None, [], [])])
  let ft_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(ft_idx)))
  let assert Ok(#(mb, ft2_idx)) = wasm.add_type(mb, wasm.Func(None, [], []))
  // f implicitly has type ft
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft_ref)
  let assert Ok(gb) =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
  let assert Ok(_mb) = wasm.finalize_global(mb, gb)
}

// WASM testsuite/type-rec.wast #6
pub fn type_rec_implicit_function_types_c_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, [ft_idx, 1])) =
    wasm.add_type_group(mb, [wasm.Func(None, [], []), wasm.Struct(None, [])])
  let ft_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(ft_idx)))
  let assert Ok(#(mb, ft2_idx)) = wasm.add_type(mb, wasm.Func(None, [], []))
  // f does not implicitly have type ft
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft_ref)
  let assert Error("Expected (ref 0) at height 0 but got (ref 2)") =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
}

// WASM testsuite/type-rec.wast #7
pub fn type_rec_implicit_function_types_d_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, [ft_idx, 1])) =
    wasm.add_type_group(mb, [wasm.Func(None, [], []), wasm.Func(None, [], [])])
  let ft_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(ft_idx)))
  let assert Ok(#(mb, ft2_idx)) = wasm.add_type(mb, wasm.Func(None, [], []))
  // f does not implicitly have type ft
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft_ref)
  let assert Error("Expected (ref 0) at height 0 but got (ref 2)") =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
}

// WASM testsuite/type-rec.wast #8
pub fn type_rec_match_recursive_a_test() {
  let mb = wasm.create_module_builder(None)
  let ft1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft1_ref)]),
    ])
  let ft2_idx = 2
  let ft2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(ft2_idx)))
  let assert Ok(#(mb, [2, 3])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft2_ref)]),
    ])
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft1_ref)
  let assert Ok(gb) =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
  let assert Ok(_mb) = wasm.finalize_global(mb, gb)
}

// WASM testsuite/type-rec.wast #9
pub fn type_rec_match_recursive_b_test() {
  let mb = wasm.create_module_builder(None)
  let f1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, f1_ref)]),
    ])
  let f2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(2)))
  let assert Ok(#(mb, [2, 3])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, f2_ref)]),
    ])
  let g1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(4)))
  let assert Ok(#(mb, [4, 5])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(
        None,
        list.map([f1_ref, f1_ref, f2_ref, f2_ref, g1_ref], wasm.ValueType(
          None,
          wasm.Immutable,
          _,
        )),
      ),
    ])
  let g2_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(6)))
  let assert Ok(#(mb, [g2_idx, 7])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(
        None,
        list.map([f1_ref, f2_ref, f1_ref, f2_ref, g2_ref], wasm.ValueType(
          None,
          wasm.Immutable,
          _,
        )),
      ),
    ])
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(g2_idx, None, None))
  let assert Ok(#(mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, g1_ref)
  let assert Ok(gb) =
    list.try_fold([wasm.RefFunc(0), wasm.End], gb, wasm.add_instruction)
  let assert Ok(_mb) = wasm.finalize_global(mb, gb)
}

// WASM testsuite/type-rec.wast #10
pub fn type_rec_match_recursive_c_test() {
  let mb = wasm.create_module_builder(None)
  let ft1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft1_ref)]),
    ])
  let ft2_idx = 2
  let assert Ok(#(mb, [2, 3])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft1_ref)]),
    ])
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft1_ref)
  let assert Error("Expected (ref 0) at height 0 but got (ref 2)") =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
}

// WASM testsuite/type-rec.wast #11
pub fn type_rec_match_recursive_d_test() {
  let mb = wasm.create_module_builder(None)
  let ft0_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft0_ref)]),
    ])
  let assert Ok(#(mb, [2, 3])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft0_ref)]),
    ])
  let ft1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(2)))
  let assert Ok(#(mb, [ft2_idx, 5])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, ft1_ref)]),
    ])
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft1_ref)
  let assert Error("Expected (ref 2) at height 0 but got (ref 4)") =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
}

// WASM testsuite/type-rec.wast #12
pub fn type_rec_match_recursive_e_test() {
  let mb = wasm.create_module_builder(None)
  let ft1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, []),
    ])
  let ft2_idx = 3
  let assert Ok(#(mb, [2, 3])) =
    wasm.add_type_group(mb, [
      wasm.Struct(None, []),
      wasm.Func(None, [], []),
    ])
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft1_ref)
  let assert Error("Expected (ref 0) at height 0 but got (ref 3)") =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
}

// WASM testsuite/type-rec.wast #13
pub fn type_rec_match_recursive_f_test() {
  let mb = wasm.create_module_builder(None)
  let ft1_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let assert Ok(#(mb, [0, 1])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, []),
    ])
  let ft2_idx = 2
  let assert Ok(#(mb, [2, 3, 4])) =
    wasm.add_type_group(mb, [
      wasm.Func(None, [], []),
      wasm.Struct(None, []),
      wasm.Func(None, [], []),
    ])
  let assert Ok(#(mb, _fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(ft2_idx, None, None),
    )
  let f_idx = 0
  let assert Ok(#(_mb, gb)) =
    wasm.create_global_builder(mb, None, wasm.Immutable, ft1_ref)
  let assert Error("Expected (ref 0) at height 0 but got (ref 2)") =
    list.try_fold([wasm.RefFunc(f_idx), wasm.End], gb, wasm.add_instruction)
}

// WASM testsuite/type-subtyping.wast #1
pub fn type_subtyping_definitions_a_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(_) =
    list.try_fold(
      [
        // $e0
        wasm.SubOpen(
          [],
          wasm.Array(None, wasm.ValueType(None, wasm.Immutable, wasm.I32)),
        ),
        // $e1
        wasm.SubOpen(
          [0],
          wasm.Array(None, wasm.ValueType(None, wasm.Immutable, wasm.I32)),
        ),
        // $e2
        wasm.SubOpen(
          [],
          wasm.Array(
            None,
            wasm.ValueType(
              None,
              wasm.Immutable,
              // anyref
              wasm.Ref(wasm.Nullable(wasm.HeapAny)),
            ),
          ),
        ),
        // $e3
        wasm.SubOpen(
          [],
          wasm.Array(
            None,
            wasm.ValueType(
              None,
              wasm.Immutable,
              wasm.Ref(wasm.Nullable(wasm.HeapType(0))),
            ),
          ),
        ),
        // $e4
        wasm.SubOpen(
          [],
          wasm.Array(
            None,
            wasm.ValueType(
              None,
              wasm.Immutable,
              // anyref
              wasm.Ref(wasm.NonNull(wasm.HeapType(1))),
            ),
          ),
        ),
        // $m1
        wasm.SubOpen(
          [],
          wasm.Array(None, wasm.ValueType(None, wasm.Mutable, wasm.I32)),
        ),
        // $e1
        wasm.SubOpen(
          [5],
          wasm.Array(None, wasm.ValueType(None, wasm.Mutable, wasm.I32)),
        ),
      ],
      mb,
      fn(mb, t) {
        wasm.add_sub_type(mb, t)
        |> result.map(pair.first)
      },
    )
}

// WASM testsuite/type-subtyping.wast #2
pub fn type_subtyping_definitions_b_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(_) =
    list.try_fold(
      [
        wasm.SubOpen([], wasm.Struct(None, [])),
        wasm.SubOpen([0], wasm.Struct(None, [])),
        wasm.SubOpen(
          [1],
          wasm.Struct(None, [wasm.ValueType(None, wasm.Immutable, wasm.I32)]),
        ),
        wasm.SubOpen(
          [2],
          wasm.Struct(None, [
            wasm.ValueType(None, wasm.Immutable, wasm.I32),
            wasm.ValueType(
              None,
              wasm.Immutable,
              wasm.Ref(wasm.Nullable(wasm.HeapType(0))),
            ),
          ]),
        ),
        wasm.SubOpen(
          [3],
          wasm.Struct(None, [
            wasm.ValueType(None, wasm.Immutable, wasm.I32),
            wasm.ValueType(
              None,
              wasm.Immutable,
              wasm.Ref(wasm.NonNull(wasm.HeapType(0))),
            ),
            wasm.ValueType(None, wasm.Mutable, wasm.I64),
          ]),
        ),
        wasm.SubOpen(
          [4],
          wasm.Struct(None, [
            wasm.ValueType(None, wasm.Immutable, wasm.I32),
            wasm.ValueType(
              None,
              wasm.Immutable,
              wasm.Ref(wasm.NonNull(wasm.HeapType(1))),
            ),
            wasm.ValueType(None, wasm.Mutable, wasm.I64),
          ]),
        ),
      ],
      mb,
      fn(mb, t) { wasm.add_sub_type(mb, t) |> result.map(pair.first) },
    )
}

// WASM testsuite/type-subtyping.wast #3
pub fn type_subtyping_definitions_c_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(_) =
    list.try_fold(
      [
        wasm.SubOpen([], wasm.Struct(None, [])),
        wasm.SubOpen([0], wasm.Struct(None, [])),
        wasm.SubOpen(
          [],
          wasm.Func(None, [wasm.Ref(wasm.NonNull(wasm.HeapType(1)))], [
            wasm.Ref(wasm.Nullable(wasm.HeapAny)),
          ]),
        ),
        wasm.SubOpen(
          [2],
          wasm.Func(None, [wasm.Ref(wasm.NonNull(wasm.HeapType(0)))], [
            wasm.Ref(wasm.NonNull(wasm.HeapAny)),
          ]),
        ),
        wasm.SubOpen(
          [3],
          wasm.Func(None, [wasm.Ref(wasm.Nullable(wasm.HeapType(0)))], [
            wasm.Ref(wasm.NonNull(wasm.HeapType(0))),
          ]),
        ),
        wasm.SubOpen(
          [4],
          wasm.Func(None, [wasm.Ref(wasm.Nullable(wasm.HeapStruct))], [
            wasm.Ref(wasm.NonNull(wasm.HeapType(1))),
          ]),
        ),
      ],
      mb,
      fn(mb, t) { wasm.add_sub_type(mb, t) |> result.map(pair.first) },
    )
}

// WASM testsuite/br_table.wast #1.1
pub fn br_table_type_i32_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.I32Const(zero),
        wasm.BranchTable([0], 0),
        wasm.I32CntTZ,
        wasm.Drop,
        wasm.End,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

// WASM testsuite/br_table.wast #1.4
pub fn br_table_type_f64_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.I32Const(zero),
        wasm.BranchTable([0], 0),
        wasm.F64Neg,
        wasm.Drop,
        wasm.End,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

// WASM testsuite/br_table.wast #1.8
pub fn br_table_type_f64_value_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], [wasm.F64]))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockValue(wasm.F64)),
        wasm.F64Const(wasm.Finite(4.0)),
        wasm.I32Const(zero),
        wasm.BranchTable([0], 0),
        wasm.F64Neg,
        wasm.End,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

// WASM testsuite/br_table.wast #1.13
pub fn br_table_multiple_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32], [wasm.I32]))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.Block(wasm.BlockEmpty),
        wasm.Block(wasm.BlockEmpty),
        wasm.Block(wasm.BlockEmpty),
        wasm.Block(wasm.BlockEmpty),
        wasm.LocalGet(0),
        wasm.BranchTable([3, 2, 1, 0], 4),
        wasm.I32Const(zero),
        wasm.Return,
        wasm.End,
        wasm.I32Const(zero),
        wasm.Return,
        wasm.End,
        wasm.I32Const(zero),
        wasm.Return,
        wasm.End,
        wasm.I32Const(zero),
        wasm.Return,
        wasm.End,
        wasm.I32Const(zero),
        wasm.Return,
        wasm.End,
        wasm.I32Const(zero),
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

// WASM testsuite/br_table.wast #1.19
pub fn br_table_as_block_value_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], [wasm.I32]))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockValue(wasm.I32)),
        wasm.Nop,
        wasm.Nop,
        wasm.I32Const(zero),
        wasm.I32Const(zero),
        wasm.BranchTable([0, 0], 0),
        wasm.End,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

// WASM testsuite/br_table.wast #2
pub fn br_table_type_arg_void_vs_num_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], [wasm.I32]))
  let assert Ok(#(_mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Error("Too many values on the stack") =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.I32Const(zero),
        wasm.BranchTable([], 0),
        wasm.I32Const(zero),
        wasm.End,
        // wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
}

// WASM testsuite/br_table.wast #3
pub fn br_table_type_arg_empty_vs_num_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], [wasm.I32]))
  let assert Ok(#(_mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Error("Too few values on the stack") =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.BranchTable([], 0),
        wasm.I32Const(zero),
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
}

// WASM testsuite/br_table.wast #8
pub fn br_table_type_arg_num_vs_arg_num_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], [wasm.I32]))
  let assert Ok(#(_mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Error("Label $0 arity does not equal that of label $1") =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.Block(wasm.BlockValue(wasm.F32)),
        wasm.F32Const(wasm.Finite(0.0)),
        wasm.I32Const(zero),
        wasm.BranchTable([0], 1),
      ],
      fb,
      wasm.add_instruction,
    )
}

// WASM testsuite/br_table.wast #9
pub fn br_table_mismatched_block_types_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(_mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Error("Expected i64 at height 0 but got i32") =
    list.try_fold(
      [
        wasm.Block(wasm.BlockValue(wasm.I32)),
        wasm.Block(wasm.BlockValue(wasm.I64)),
        wasm.I32Const(zero),
        wasm.I32Const(zero),
        wasm.BranchTable([0], 1),
      ],
      fb,
      wasm.add_instruction,
    )
}

// WASM testsuite/br_table.wast #?
pub fn br_table_unbound_label_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, _)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(_mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(0, None, None))
  let assert Error("Too few labels on the stack") =
    list.try_fold(
      [
        wasm.Block(wasm.BlockEmpty),
        wasm.I32Const(zero),
        wasm.BranchTable([2], 1),
      ],
      fb,
      wasm.add_instruction,
    )
}

pub fn call_indirect_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, caller_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, callee_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.F64, wasm.I32], []))
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(0, None),
      wasm.HeapFunc,
    )
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(caller_type_idx, None, None),
    )
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.F64Const(wasm.Finite(1.0)),
        wasm.I32Const(zero),
        wasm.I32Const(zero),
        wasm.CallIndirect(0, callee_type_idx),
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

// WASM testsuite/call_indirect.wast #?
pub fn call_indirect_type_second_num_vs_num_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, caller_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, callee_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.F64, wasm.I32], []))
  let assert Ok(mb) =
    wasm.add_table_default(
      mb,
      wasm.Address32,
      wasm.Limits(0, None),
      wasm.HeapFunc,
    )
  let assert Ok(#(_mb, fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(caller_type_idx, None, None),
    )
  let assert Error("Expected i32 at height 1 but got f64") =
    list.try_fold(
      [
        wasm.I32Const(zero),
        wasm.F64Const(wasm.Finite(1.0)),
        wasm.I32Const(zero),
        wasm.CallIndirect(0, callee_type_idx),
      ],
      fb,
      wasm.add_instruction,
    )
}

pub fn try_table_test() {
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, f_type_idx)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, g_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [], [wasm.I32, wasm.I32]))
  let assert Ok(#(mb, tag_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32, wasm.I32], []))
  use mb <- result.try(wasm.add_tag(mb, tag_type_idx))
  let assert Ok(#(mb, [_, fb])) =
    wasm.create_function_builders(
      mb,
      list.map([f_type_idx, f_type_idx], wasm.FunctionSignature(_, None, None)),
    )
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockTypeUse(g_type_idx)),
        wasm.TryTable(wasm.BlockEmpty, [wasm.Catch(0, 0)]),
        wasm.Call(0),
        // end try block
        wasm.End,
        wasm.Return,
        // end outer block
        wasm.End,
        wasm.Drop,
        wasm.Drop,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

pub fn try_table_ref_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, f_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32], [wasm.I32]))
  let assert Ok(#(mb, tag_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32], []))
  let assert Ok(#(mb, block_type_idx)) =
    wasm.add_type(
      mb,
      wasm.Func(None, [], [wasm.I32, wasm.Ref(wasm.Nullable(wasm.HeapExn))]),
    )
  use mb <- result.try(wasm.add_tag(mb, tag_type_idx))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(f_type_idx, None, None),
    )
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockTypeUse(block_type_idx)),
        wasm.TryTable(wasm.BlockValue(wasm.I32), [
          // jump to outer block (0?), throwing tag index 0
          wasm.CatchRef(0, 0),
        ]),
        wasm.LocalGet(0),
        wasm.Throw(0),
        wasm.I32Const(zero),
        // end try block
        wasm.End,
        wasm.Return,
        // end outer block
        wasm.End,
        wasm.Drop,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

pub fn try_table_empty_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, f_type_idx)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, block_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32], []))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(f_type_idx, None, None),
    )
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.I32Const(zero),
        wasm.TryTable(wasm.BlockTypeUse(block_type_idx), []),
        wasm.Drop,
        wasm.End,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

pub fn if_else_with_params_test() {
  let assert Ok(zero) = wasm.int32_signed(0)
  let assert Ok(#(mb, fb)) =
    simple_func([wasm.I32], [], [
      wasm.I32Const(zero),
      wasm.I32Const(zero),
      wasm.If(wasm.BlockTypeUse(0)),
      wasm.Drop,
      wasm.Else,
      wasm.Drop,
      wasm.End,
      wasm.End,
    ])
  let assert Ok(_mb) = wasm.finalize_function(mb, fb)
}

pub fn loop_multi_value_test() {
  let assert Ok(i32) = wasm.int32_signed(0)
  let assert Ok(i64) = wasm.int64_signed(0)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, f_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [], [wasm.I32, wasm.I32, wasm.I64]))
  let assert Ok(#(mb, l_type_idx)) =
    wasm.add_type(mb, wasm.Func(None, [wasm.I32, wasm.I32, wasm.I64], []))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(f_type_idx, None, None),
    )
  let assert Ok(fb) =
    list.try_fold(
      [
        wasm.Block(wasm.BlockTypeUse(f_type_idx)),
        wasm.I32Const(i32),
        wasm.I32Const(i32),
        wasm.I64Const(i64),
        wasm.Loop(wasm.BlockTypeUse(l_type_idx)),
        wasm.Block(wasm.BlockEmpty),
        wasm.I32Const(i32),
        wasm.I32Const(i32),
        wasm.I64Const(i64),
        wasm.Branch(2),
        // End inner block
        wasm.End,
        wasm.I32Const(i32),
        wasm.I32Const(i32),
        wasm.I64Const(i64),
        wasm.Branch(0),
        // End loop
      // wasm.End,
      // wasm.I32Const(i32),
      // wasm.I32Const(i32),
      // wasm.I64Const(i64),
      // End outer block
      // wasm.End,
      // wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
}

const magic = <<0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00>>

pub fn emit_empty_module_test() {
  let mb = wasm.create_module_builder(None)
  wasm.emit_module(mb, memory_output_stream())
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(Ok(magic))
}

pub fn emit_basic_function_test() {
  // sec id = 1, size = 7 bytes, len = 1
  let type_sec_header = <<0x01, 0x07, 0x01>>
  // 0x60, n = 2 params, i64, i64, n = 1 result, i64 
  let func_type = <<0x60, 0x02, 0x7e, 0x7e, 0x01, 0x7e>>
  // sec id = 3, size = 2, len = 1, type id = 0
  let func_sec = <<0x03, 0x02, 0x01, 0x00>>
  // sec id = 7, size = 8 bytes, len = 1
  let export_sec_header = <<0x07, 0x08, 0x01>>
  // export len = 4, "plus", func (0), id = 0
  let func_export = <<0x04, "plus":utf8, 0x00, 0x00>>
  // sec id = 10, size = 9 bytes, len = 1
  let code_sec_header = <<0x0a, 0x09, 0x01>>
  // size = 7 bytes, 0 locals, local.get 0, local.get 1, i64.add, end
  let func_code = <<0x07, 0x00, 0x20, 0x00, 0x20, 0x01, 0x7c, 0x0b>>

  simple_func([wasm.I64, wasm.I64], [wasm.I64], [
    wasm.LocalGet(0),
    wasm.LocalGet(1),
    wasm.I64Add,
    wasm.End,
  ])
  |> result.try(fn(pair) {
    let #(mb, fb) = pair
    wasm.finalize_function(mb, fb)
  })
  |> result.try(wasm.add_export(_, wasm.ExportFunction("plus", 0)))
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(
    Ok(<<
      magic:bits,
      type_sec_header:bits,
      func_type:bits,
      func_sec:bits,
      export_sec_header:bits,
      func_export:bits,
      code_sec_header:bits,
      func_code:bits,
    >>),
  )
}

pub fn emit_basic_function_with_names_test() {
  // type, func, code (as previous test but s/i64/f64/ and without the export)
  let regular_sections = <<
    0x01, 0x07, 0x01, 0x60, 0x02, 0x7c, 0x7c, 0x01, 0x7c, 0x03, 0x02, 0x01, 0x00,
    0x0a, 0x09, 0x01, 0x07, 0x00, 0x20, 0x00, 0x20, 0x01, 0xa0, 0x0b,
  >>
  // sec id = 0, size = 38 bytes(?), len = 4, "name"
  let name_sec_header = <<0x00, 0x26, 0x04, "name":utf8>>
  // module subsection: id = 0, size = 8 bytes, len = 7, "add_f64"
  let name_sub_module = <<0x00, 0x08, 0x07, "add_f64":utf8>>
  // function subsection: id = 1, size = 4 bytes, 1 assoc, func id 0, len = 1, "f"
  let name_sub_function = <<0x01, 0x04, 0x01, 0x00, 0x01, "f":utf8>>
  // local subsection: id = 2, size = 9, 1 assoc, func id 0, 2 assocs, local 0, len = 1, "x"
  let name_sub_locals = <<
    0x02, 0x09, 0x01, 0x00, 0x02, 0x00, 0x01, "x":utf8, 0x01, 0x01, "y":utf8,
  >>
  // type subsection: id = 4, size = 4, 1 assoc, type id 0, len = 1, "t"
  let name_sub_types = <<0x04, 0x04, 0x01, 0x00, 0x01, "t":utf8>>

  let mb = wasm.create_module_builder(Some("add_f64"))
  wasm.add_type(mb, wasm.Func(Some("t"), [wasm.F64, wasm.F64], [wasm.F64]))
  |> result.map(fn(res) {
    let #(mb, _index) = res
    mb
  })
  |> result.try(wasm.create_function_builder(
    _,
    wasm.FunctionSignature(0, Some("f"), Some(["x", "y"])),
  ))
  |> result.try(fn(res) {
    let #(mb, fb) = res
    list.try_fold(
      [wasm.LocalGet(0), wasm.LocalGet(1), wasm.F64Add, wasm.End],
      fb,
      wasm.add_instruction,
    )
    |> result.try(wasm.finalize_function(mb, _))
  })
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(
    Ok(<<
      magic:bits,
      regular_sections:bits,
      name_sec_header:bits,
      name_sub_module:bits,
      name_sub_function:bits,
      name_sub_locals:bits,
      name_sub_types:bits,
    >>),
  )
}

pub fn emit_locals_and_blocks_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let assert Ok(one) = wasm.int32_unsigned(1)
  let mb = wasm.create_module_builder(None)
  wasm.add_type(mb, wasm.Func(None, [wasm.I32], [wasm.I32]))
  |> result.map(pair.first)
  |> result.try(wasm.create_function_builder(
    _,
    wasm.FunctionSignature(0, None, None),
  ))
  |> result.try(fn(res) {
    // Add two locals
    let #(mb, fb) = res
    wasm.add_local(fb, wasm.I32, None)
    |> result.map(pair.first)
    |> result.try(wasm.add_local(_, wasm.I32, None))
    |> result.map(pair.first)
    |> result.map(pair.new(mb, _))
  })
  |> result.try(fn(res) {
    let #(mb, fb) = res
    list.try_fold(
      [
        wasm.I32Const(zero),
        wasm.LocalSet(1),
        wasm.I32Const(one),
        wasm.LocalSet(2),
        wasm.Block(wasm.BlockEmpty),
        wasm.Loop(wasm.BlockEmpty),
        wasm.LocalGet(0),
        wasm.I32EqZ,
        wasm.BranchIf(1),
        wasm.LocalGet(2),
        wasm.LocalGet(1),
        wasm.LocalGet(2),
        wasm.I32Add,
        wasm.LocalSet(2),
        wasm.LocalSet(1),
        wasm.LocalGet(0),
        wasm.I32Const(one),
        wasm.I32Sub,
        wasm.LocalSet(0),
        wasm.Branch(0),
        wasm.End,
        wasm.Unreachable,
        wasm.End,
        wasm.LocalGet(1),
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
    |> result.try(wasm.finalize_function(mb, _))
  })
  |> result.try(wasm.add_export(_, wasm.ExportFunction("fib", 0)))
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> result.map(section_content(_, 10))
  |> should.equal(
    Ok(<<
      // one func, 46 bytes, locals = 2xi32
      0x01, 0x2e, 0x01, 0x02, 0x7f,
      // i32.const 0, set 1, i32.const 1, set 2
      0x41, 0x00, 0x21, 0x01, 0x41, 0x01, 0x21, 0x02,
      // block empty, loop empty, get 0, i32.eqz, br_if 1
      0x02, 0x40, 0x03, 0x40, 0x20, 0x00, 0x45, 0x0d, 0x01,
      // get 2, get 1, get 2, i32.add, set 2, set 1
      0x20, 0x02, 0x20, 0x01, 0x20, 0x02, 0x6a, 0x21, 0x02, 0x21, 0x01,
      // get 0, i32.const 1, i32.sub, set 0
      0x20, 0x00, 0x41, 0x01, 0x6b, 0x21, 0x00,
      // break 0, end, unreachable, end, get 1, end
      0x0c, 0x00, 0x0b, 0x00, 0x0b, 0x20, 0x01, 0x0b,
    >>),
  )
}

pub fn emit_large_i32_test() {
  // This very large unsigned int32 is reinterpreted as signed -2
  let assert Ok(large) = wasm.int32_unsigned(0xFFFFFFFE)
  let mb = wasm.create_module_builder(None)
  let assert Ok(#(mb, tidx)) = wasm.add_type(mb, wasm.Func(None, [], []))
  let assert Ok(#(mb, fb)) =
    wasm.create_function_builder(mb, wasm.FunctionSignature(tidx, None, None))
  let assert Ok(fb) =
    list.try_fold(
      [wasm.I32Const(large), wasm.Drop, wasm.End],
      fb,
      wasm.add_instruction,
    )
  let assert Ok(mb) = wasm.finalize_function(mb, fb)
  let assert Ok(<<0x01, 0x05, 0x00, 0x41, 0x7e, 0x1a, 0x0b>>) =
    wasm.emit_module(mb, memory_output_stream())
    |> result.map(bytes_tree.to_bit_array)
    |> result.map(section_content(_, 10))
}

pub fn emit_memory_instructions_test() {
  let assert Ok(zero) = wasm.int32_unsigned(0)
  let mb = wasm.create_module_builder(None)
  wasm.add_type(mb, wasm.Func(None, [], []))
  |> result.map(pair.first)
  |> result.try(wasm.add_memory(_, wasm.Address32, wasm.Limits(1, None)))
  |> result.try(wasm.add_memory(_, wasm.Address32, wasm.Limits(1, None)))
  |> result.try(wasm.create_function_builder(
    _,
    wasm.FunctionSignature(0, None, None),
  ))
  |> result.try(fn(res) {
    let #(mb, fb) = res
    list.try_fold(
      [
        wasm.I32Const(zero),
        wasm.I32Const(zero),
        wasm.I32Load(0, 0, 0),
        wasm.I32Store(1, 0, 0),
        wasm.MemorySize(0),
        wasm.Drop,
        wasm.MemorySize(1),
        wasm.Drop,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
    |> result.try(wasm.finalize_function(mb, _))
  })
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> result.map(section_content(_, 10))
  |> should.equal(
    Ok(<<
      // one func, 19 bytes, no locals
      0x01, 0x13, 0x00,
      // i32.const 0, i32.const 0
      0x41, 0x00, 0x41, 0x00,
      // i32.load (0) align=0 offset=0
      0x28, 0x00, 0x00,
      // i32.store (1) align=0 offset=0
      0x36, 0x40, 0x01, 0x00,
      // memory.size 0, drop, memory.size 1, drop
      0x3f, 0x00, 0x1a, 0x3f, 0x01, 0x1a,
      // end
      0x0b,
    >>),
  )
}

pub fn emit_reftypes_and_global_import_test() {
  let any_ref = wasm.Ref(wasm.NonNull(wasm.HeapAny))
  let maybe_list_ref = wasm.Ref(wasm.Nullable(wasm.HeapType(0)))
  let list_ref = wasm.Ref(wasm.NonNull(wasm.HeapType(0)))
  let mb = wasm.create_module_builder(None)
  // define the list type, the reducer type, and the fold type
  wasm.add_type(
    mb,
    wasm.Struct(None, [
      wasm.ValueType(None, wasm.Immutable, any_ref),
      wasm.ValueType(None, wasm.Immutable, maybe_list_ref),
    ]),
  )
  |> result.map(pair.first)
  |> result.try(wasm.add_type(_, wasm.Func(None, [any_ref, any_ref], [any_ref])))
  |> result.map(pair.first)
  |> result.try(wasm.add_type(
    _,
    wasm.Func(
      None,
      [list_ref, any_ref, wasm.Ref(wasm.NonNull(wasm.HeapType(1)))],
      [any_ref],
    ),
  ))
  |> result.map(pair.first)
  |> result.try(wasm.import_global(
    _,
    None,
    wasm.Immutable,
    list_ref,
    wasm.ImportSource("runtime", "empty_list"),
  ))
  |> result.try(wasm.create_function_builder(
    _,
    wasm.FunctionSignature(2, None, None),
  ))
  |> result.try(fn(res) {
    let #(mb, fb) = res
    list.try_fold(
      [
        wasm.GlobalGet(0),
        wasm.LocalGet(0),
        wasm.RefEq,
        wasm.If(wasm.BlockEmpty),
        wasm.LocalGet(1),
        wasm.Return,
        wasm.Else,
        wasm.LocalGet(0),
        wasm.StructGet(0, 1),
        wasm.RefAsNonNull,
        wasm.LocalGet(1),
        wasm.LocalGet(0),
        wasm.StructGet(0, 0),
        wasm.LocalGet(2),
        wasm.CallRef(1),
        wasm.LocalGet(2),
        wasm.ReturnCall(0),
        wasm.End,
        wasm.Unreachable,
        wasm.End,
      ],
      fb,
      wasm.add_instruction,
    )
    |> result.try(wasm.finalize_function(mb, _))
  })
  |> result.try(wasm.add_export(_, wasm.ExportFunction("fold", 0)))
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(
    Ok(<<
      // magic
      0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
      // type section, 29 bytes, len = 3
      0x01, 0x1d, 0x03,
      // type 0 - struct, 2 members, non-null any const, nullable ref 0 const
      0x5f, 0x02, 0x64, 0x6e, 0x00, 0x63, 0x00, 0x00,
      // type 1 - func, 2 params, non-null any, non-null any, 1 result, non-null any
      0x60, 0x02, 0x64, 0x6e, 0x64, 0x6e, 0x01, 0x64, 0x6e,
      // type 2 - func, 3 params, non-null 0, non-null any, non-null 1, 1 result non-null any
      0x60, 0x03, 0x64, 0x00, 0x64, 0x6e, 0x64, 0x01, 0x01, 0x64, 0x6e,
      // import section, 24 bytes, len = 1
      0x02, 0x18, 0x01,
      // module name (7 bytes)
      0x07, 0x72, 0x75, 0x6e, 0x74, 0x69, 0x6d, 0x65,
      // import name (10 bytes)
      0x0a, 0x65, 0x6d, 0x70, 0x74, 0x79, 0x5f, 0x6c, 0x69, 0x73, 0x74,
      // imported type - global non-null 0 const
      0x03, 0x64, 0x00, 0x00,
      // function section
      0x03, 0x02, 0x01, 0x02,
      // export section
      0x07, 0x08, 0x01, 0x04, 0x66, 0x6f, 0x6c, 0x64, 0x00, 0x00,
      // code section
      0x0a, 0x28, 0x01, 0x26, 0x00, 0x23, 0x00, 0x20, 0x00, 0xd3, 0x04, 0x40,
      0x20, 0x01, 0x0f, 0x05, 0x20, 0x00, 0xfb, 0x02, 0x00, 0x01, 0xd4, 0x20,
      0x01, 0x20, 0x00, 0xfb, 0x02, 0x00, 0x00, 0x20, 0x02, 0x14, 0x01, 0x20,
      0x02, 0x12, 0x00, 0x0b, 0x00, 0x0b,
    >>),
  )
}

pub fn emit_data_and_memory_test() {
  let do_it = fn() {
    let assert Ok(zero) = wasm.int32_unsigned(0)
    let assert Ok(twelve) = wasm.int32_unsigned(12)
    let mb = wasm.create_module_builder(None)
    use #(mb, type_index_greeter) <- result.try(wasm.add_type(
      mb,
      wasm.Func(None, [wasm.I32], [wasm.I32]),
    ))
    use #(mb, gb) <- result.try(wasm.create_global_builder(
      mb,
      None,
      wasm.Immutable,
      wasm.I32,
    ))
    use gb <- result.try(wasm.add_instruction(gb, wasm.I32Const(twelve)))
    use gb <- result.try(wasm.add_instruction(gb, wasm.End))
    use mb <- result.try(wasm.finalize_global(mb, gb))
    use mb <- result.try(wasm.add_memory(
      mb,
      wasm.Address32,
      wasm.Limits(1, None),
    ))
    use mb <- result.try(wasm.add_passive_data(mb, <<"Hello, WASM!":utf8>>))
    use #(mb, fb) <- result.try(wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(type_index_greeter, None, None),
    ))
    use fb <- result.try(list.try_fold(
      over: [
        // target memory address
        wasm.LocalGet(0),
        // source data address
        wasm.I32Const(zero),
        // number of bytes
        wasm.GlobalGet(0),
        // get bytes from data segment 0
        wasm.MemoryInit(0, 0),
        // return length
        wasm.GlobalGet(0),
        // terminate the function
        wasm.End,
      ],
      from: fb,
      with: wasm.add_instruction,
    ))
    use mb <- result.try(wasm.finalize_function(mb, fb))
    // Export the "greet" function
    use mb <- result.try(wasm.add_export(mb, wasm.ExportFunction("greet", 0)))
    // Export the memory
    wasm.add_export(mb, wasm.ExportMemory("memory", 0))
  }
  do_it()
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(
    Ok(<<
      0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00, 0x01, 0x06, 0x01, 0x60,
      0x01, 0x7f, 0x01, 0x7f, 0x03, 0x02, 0x01, 0x00, 0x05, 0x03, 0x01, 0x00,
      0x01, 0x06, 0x06, 0x01, 0x7f, 0x00, 0x41, 0x0c, 0x0b, 0x07, 0x12, 0x02,
      0x05, 0x67, 0x72, 0x65, 0x65, 0x74, 0x00, 0x00, 0x06, 0x6d, 0x65, 0x6d,
      0x6f, 0x72, 0x79, 0x02, 0x00, 0x0c, 0x01, 0x01, 0x0a, 0x10, 0x01, 0x0e,
      0x00, 0x20, 0x00, 0x41, 0x00, 0x23, 0x00, 0xfc, 0x08, 0x00, 0x00, 0x23,
      0x00, 0x0b, 0x0b, 0x0f, 0x01, 0x01, 0x0c, 0x48, 0x65, 0x6c, 0x6c, 0x6f,
      0x2c, 0x20, 0x57, 0x41, 0x53, 0x4d, 0x21,
    >>),
  )
}

pub fn emit_active_memory_init_test() {
  {
    let assert Ok(zero) = wasm.int32_unsigned(0)
    let assert Ok(twelve) = wasm.int32_unsigned(12)
    let mb = wasm.create_module_builder(None)
    use #(mb, type_index_greeter) <- result.try(wasm.add_type(
      mb,
      wasm.Func(None, [wasm.I32], [wasm.I32]),
    ))
    use #(mb, gb) <- result.try(wasm.create_global_builder(
      mb,
      None,
      wasm.Immutable,
      wasm.I32,
    ))
    use gb <- result.try(wasm.add_instruction(gb, wasm.I32Const(twelve)))
    use gb <- result.try(wasm.add_instruction(gb, wasm.End))
    use mb <- result.try(wasm.finalize_global(mb, gb))
    use mb <- result.try(wasm.add_memory(
      mb,
      wasm.Address32,
      wasm.Limits(1, None),
    ))
    use db <- result.try(wasm.create_active_data_builder(
      mb,
      <<"Hello, WASM!":utf8>>,
      0,
    ))
    use db <- result.try(wasm.add_instruction(db, wasm.I32Const(zero)))
    use db <- result.try(wasm.add_instruction(db, wasm.End))
    use mb <- result.try(wasm.finalize_active_data(mb, db))
    use #(mb, fb) <- result.try(wasm.create_function_builder(
      mb,
      wasm.FunctionSignature(type_index_greeter, None, None),
    ))
    use fb <- result.try(list.try_fold(
      over: [
        // target memory address
        wasm.LocalGet(0),
        // source data address
        wasm.I32Const(zero),
        // number of bytes
        wasm.GlobalGet(0),
        // get bytes initialized memory
        wasm.MemoryCopy(0, 0),
        // return length
        wasm.GlobalGet(0),
        // terminate the function
        wasm.End,
      ],
      from: fb,
      with: wasm.add_instruction,
    ))
    use mb <- result.try(wasm.finalize_function(mb, fb))
    // Export the "greet" function
    use mb <- result.try(wasm.add_export(mb, wasm.ExportFunction("greet", 0)))
    // Export the memory
    wasm.add_export(mb, wasm.ExportMemory("memory", 0))
  }
  |> result.map_error(wasm.ValidationError)
  |> result.try(wasm.emit_module(_, memory_output_stream()))
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(
    Ok(<<
      0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00, 0x01, 0x06, 0x01, 0x60,
      0x01, 0x7f, 0x01, 0x7f, 0x03, 0x02, 0x01, 0x00, 0x05, 0x03, 0x01, 0x00,
      0x01, 0x06, 0x06, 0x01, 0x7f, 0x00, 0x41, 0x0c, 0x0b, 0x07, 0x12, 0x02,
      0x05, 0x67, 0x72, 0x65, 0x65, 0x74, 0x00, 0x00, 0x06, 0x6d, 0x65, 0x6d,
      0x6f, 0x72, 0x79, 0x02, 0x00, 0x0c, 0x01, 0x01, 0x0a, 0x10, 0x01, 0x0e,
      0x00, 0x20, 0x00, 0x41, 0x00, 0x23, 0x00, 0xfc, 0x0a, 0x00, 0x00, 0x23,
      0x00, 0x0b, 0x0b, 0x12, 0x01, 0x00, 0x41, 0x00, 0x0b, 0x0c, 0x48, 0x65,
      0x6c, 0x6c, 0x6f, 0x2c, 0x20, 0x57, 0x41, 0x53, 0x4d, 0x21,
    >>),
  )
}

pub fn emit_tags_test() {
  let mb = wasm.create_module_builder(None)
  use #(mb, type_idx0) <- result.try(wasm.add_type(
    mb,
    wasm.Func(None, [wasm.I32], []),
  ))
  use #(mb, type_idx1) <- result.try(wasm.add_type(
    mb,
    wasm.Func(None, [wasm.F32, wasm.F32], []),
  ))
  use mb <- result.try(wasm.import_tag(
    mb,
    type_idx1,
    wasm.ImportSource("mod", "tag"),
  ))
  use mb <- result.map(wasm.add_tag(mb, type_idx0))
  wasm.emit_module(mb, memory_output_stream())
  |> result.map(bytes_tree.to_bit_array)
  |> should.equal(
    Ok(<<
      // magic
      0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
      // type section, 10 bytes, len = 2
      0x01, 0x0a, 0x02,
      // func type, 1 param, i32, 0 results
      0x60, 0x01, 0x7f, 0x00,
      // func type, 2 params, f32, f32, 0 results
      0x60, 0x02, 0x7d, 0x7d, 0x00,
      // import section, 12 bytes, len = 1
      0x02, 0x0c, 0x01,
      // len = 3, "mod", len = 3, "tag",
      0x03, 0x6d, 0x6f, 0x64, 0x03, 0x74, 0x61, 0x67,
      // type tag, <0>, type = 1
      0x04, 0x00, 0x01,
      // tag section, 3 bytes, len = 1, <0>, type = 0
      0x0d, 0x03, 0x01, 0x00, 0x00,
    >>),
  )
}

fn section_content(wasm: BitArray, section_id: Int) -> BitArray {
  case wasm {
    <<header:size(64)-bits, rest:bits>> if header == magic ->
      do_section_content(rest, section_id)
    _ -> <<>>
  }
}

fn do_section_content(wasm: BitArray, section_id: Int) -> BitArray {
  case wasm {
    <<id:size(8), rest:bits>> if id >= 0 && id <= 12 -> {
      gleb128.decode_unsigned(rest)
      |> result.map(fn(size) {
        let #(bytes, count) = size
        let bits = bytes * 8
        let count_bits = count * 8
        case rest {
          <<_size:size(count_bits)-bits, content:size(bits)-bits, rest:bits>> -> {
            case id == section_id {
              True -> content
              False -> do_section_content(rest, section_id)
            }
          }
          _ -> <<>>
        }
      })
      |> result.unwrap(<<>>)
    }
    _ -> <<>>
  }
}
