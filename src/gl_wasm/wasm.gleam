//// Generate binary WebAssembly modules in pure Gleam.
////
//// WebAssembly types and instructions are represented by Gleam types and
//// validation is performed as the WebAssembly is generated.

import gl_wasm/wasm/def
import gleam/bit_array
import gleam/bool
import gleam/bytes_tree.{type BytesTree, from_bit_array as bt}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/pair
import gleam/result
import gleam/string
import gleb128
import ieee_float

// --------------------------------------------------------------------------- 
// Number types
// --------------------------------------------------------------------------- 

/// Represents a 32-bit sign-agnostic int.
pub opaque type Int32 {
  Int32(int: Int)
}

/// Represents a 64-bit sign-agnostic int.
///
/// It is currently not possible to create the full range of possible Int64
/// values on the JavaScript target.
pub opaque type Int64 {
  Int64(int: Int)
}

/// A number's sign (+/-).
pub type Sign {
  Positive
  Negative
}

/// Represents any WASM float, including those not representable by Erlang floats.
pub type WasmFloat {
  Finite(value: Float)
  Infinity(sign: Sign)
  /// The payload is stored in the mantissa bits.
  /// An F32 allows 23 bits of payload, an F64 allows 52 bits.
  NaN(sign: Sign, payload: Int)
}

/// The canonical NaN value for F32
pub const f32_canon_n = 0x400_000

/// The canonical NaN value for F64
pub const f64_canon_n = 0x8_000_000_000_000

/// Create an Int32 (interpreting the number as unsigned).
pub fn int32_unsigned(n: Int) -> Result(Int32, String) {
  case n {
    n if n < 0 -> Error("Attempted to interpret negative integer as unsigned")
    n if n > int32_u_max -> Error(int.to_string(n) <> " > int32_u_max")
    n -> Ok(Int32(n))
  }
}

/// Create an Int32 (interpreting the number as signed).
pub fn int32_signed(n: Int) -> Result(Int32, String) {
  case n {
    n if n < int32_s_min -> Error(int.to_string(n) <> " < int32_s_min")
    n if n > int32_s_max -> Error(int.to_string(n) <> " > int32_s_max")
    n -> Ok(Int32(n))
  }
}

/// Create an Int64 (interpreting the number as unsigned).
///
/// Assumes Gleam's Int has at most 64-bit precision.
pub fn int64_unsigned(n: Int) -> Result(Int64, String) {
  case n {
    n if n < 0 -> Error("Attempted to interpret negative integer as unsigned")
    _ -> Ok(Int64(n))
  }
}

/// Create an Int64 (interpreting the number as signed).
///
/// Assumes Gleam's Int has at most 64-bit precision.
/// TODO: this is not true!
pub fn int64_signed(n: Int) -> Result(Int64, String) {
  Ok(Int64(n))
}

// TODO: this is *NOT* JavaScript compatible
pub const int64_u_max = 0xFFFF_FFFF_FFFF_FFFF

pub const int64_s_max = 9_223_372_036_854_775_807

pub const int64_s_min = -9_223_372_036_854_775_808

pub const int32_u_max = 4_294_967_295

pub const int32_s_min = -2_147_483_648

pub const int32_s_max = 2_147_483_647

// --------------------------------------------------------------------------- 
// Type definitions
// --------------------------------------------------------------------------- 

/// Output stream abstraction.
pub type OutputStream(s, e) {
  OutputStream(
    stream: s,
    write_bytes: fn(s, BitArray) -> Result(s, e),
    close: fn(s) -> Result(s, e),
  )
}

/// Error raised while emitting binary WebAssembly
pub type EmissionError(e) {
  ValidationError(String)
  OutputStreamError(e)
}

/// Builder to enable incremental construction of a module.
pub opaque type ModuleBuilder {
  ModuleBuilder(
    name: Option(String),
    /// type groups stored in reverse order
    types: List(List(SubType)),
    next_type_index: Int,
    /// functions stored in reverse order
    functions: List(FunctionDefinition),
    next_function_index: Int,
    /// tables stored in reverse order
    tables: List(TableDefinition),
    next_table_index: Int,
    /// memories stored in reverse order (max. 1 for now)
    memories: List(MemoryDefinition),
    next_memory_index: Int,
    /// globals stored in reverse order
    globals: List(GlobalDefinition),
    next_global_index: Int,
    /// exports stored in reverse order
    exports: List(Export),
    /// function index of the start (initalization) function
    start_function_index: Option(Int),
    /// element segments stored in reverse order
    elements: List(ElementDefinition),
    /// data segments stored in reverse order
    data: List(DataDefinition),
    /// tags stored in reverse order
    tags: List(TagDefinition),
    next_tag_index: Int,
    /// defined types for validation
    def: def.Context,
  )
}

/// Builder to enable incremental construction of a function or expression.
pub opaque type CodeBuilder {
  CodeBuilder(
    module_builder: ModuleBuilder,
    builds: BuildType,
    params: List(ValueType),
    result: List(ValueType),
    locals: List(ValueType),
    local_names: List(Option(String)),
    next_local_index: Int,
    code: List(Instruction),
    value_stack: List(StackValueType),
    label_stack: List(Label),
  )
}

/// Builder for an element segment, enables the creation of element initializers
pub opaque type ElementBuilder {
  ElementBuilder(
    module_builder: ModuleBuilder,
    builds: ElementDefinition,
    inits: List(List(Instruction)),
  )
}

type StackValueType {
  Unknown
  Known(ValueType)
}

pub type BuildType {
  BuildFunction(function_index: Int, type_index: Int, name: Option(String))
  BuildTable(address_type: AddressType, limits: Limits, ref_type: RefType)
  BuildGlobal(
    global_index: Int,
    name: Option(String),
    mutable: Mutability,
    value_type: ValueType,
  )
  BuildActiveDataOffset(init: BitArray, memory_index: Int)
  BuildActiveElementOffsetExpr(ref_type: RefType, table_index: Int)
  BuildActiveElementOffsetIdx(func_indices: List(Int), table_index: Int)
  BuildElementInitializer
}

pub type FunctionSignature {
  FunctionSignature(
    type_index: Int,
    name: Option(String),
    param_names: Option(List(String)),
  )
}

/// Functions can be defined via import or implementation. While they are being
/// constructed the `FunctionMissing` placeholder is used.
pub type FunctionDefinition {
  FunctionImport(type_index: Int, name: Option(String), from: ImportSource)
  FunctionImplementation(
    type_index: Int,
    name: Option(String),
    local_names: List(Option(String)),
    locals: List(ValueType),
    code: List(Instruction),
  )
  FunctionMissing(
    type_index: Int,
    name: Option(String),
    local_names: List(Option(String)),
  )
}

pub type GlobalDefinition {
  GlobalImport(
    name: Option(String),
    mutable: Mutability,
    value_type: ValueType,
    from: ImportSource,
  )
  GlobalInitialization(
    name: Option(String),
    mutable: Mutability,
    value_type: ValueType,
    code: List(Instruction),
  )
  GlobalMissing(
    name: Option(String),
    mutable: Mutability,
    value_type: ValueType,
  )
}

pub type TableDefinition {
  TableImport(
    address_type: AddressType,
    limits: Limits,
    ref_type: RefType,
    from: ImportSource,
  )
  TableDefault(address_type: AddressType, limits: Limits, ref_type: RefType)
  TableInitialization(
    address_type: AddressType,
    limits: Limits,
    ref_type: RefType,
    offset: List(Instruction),
  )
}

pub type MemoryDefinition {
  MemoryImport(address_type: AddressType, limits: Limits, from: ImportSource)
  MemoryDeclaration(address_type: AddressType, limits: Limits)
}

pub type ElementDefinition {
  PassiveElement(ref_type: RefType, init: ElementInitializer)
  ActiveElement(
    ref_type: RefType,
    init: ElementInitializer,
    table_index: Int,
    offset: List(Instruction),
  )
  DeclarativeElement(ref_type: RefType, init: ElementInitializer)
}

pub type ElementInitializer {
  ElementByFunctionIndex(List(Int))
  ElementByExpression(List(List(Instruction)))
}

pub type DataDefinition {
  PassiveData(init: BitArray)
  ActiveData(init: BitArray, memory_index: Int, offset: List(Instruction))
}

pub type TagDefinition {
  TagImport(type_index: Int, from: ImportSource)
  Tag(type_index: Int)
}

pub type Limits {
  Limits(min: Int, max: Option(Int))
}

/// Represents the source (module and name) of an import.
pub type ImportSource {
  ImportSource(module: String, name: String)
}

type Import {
  ImportFunction(module: String, name: String, type_index: Int)
  ImportTable(
    module: String,
    name: String,
    address_type: AddressType,
    limits: Limits,
    ref_type: RefType,
  )
  ImportMemory(
    module: String,
    name: String,
    address_type: AddressType,
    limits: Limits,
  )
  ImportGlobal(
    module: String,
    name: String,
    mutable: Mutability,
    value_type: ValueType,
  )
  ImportTag(module: String, name: String, type_index: Int)
}

pub type Export {
  ExportFunction(name: String, function_index: Int)
  ExportGlobal(name: String, global_index: Int)
  ExportTable(name: String, table_index: Int)
  ExportMemory(name: String, memory_index: Int)
  ExportTag(name: String, tag_index: Int)
}

/// Address types - i32 or i64 indices into a table or memory.
pub type AddressType {
  Address32
  Address64
}

/// Value types are the types that a variable accepts.
pub type ValueType {
  I32
  I64
  F32
  F64
  V128
  Ref(RefType)
}

/// Reference type.
pub type RefType {
  NonNull(heap_type: HeapType)
  Nullable(heap_type: HeapType)
}

/// Heap types classify the objects in the runtime store.
/// They may be abstract or concrete.
pub type HeapType {
  HeapAny
  HeapEq
  HeapI31
  HeapStruct
  HeapArray
  HeapNone
  HeapFunc
  HeapNoFunc
  HeapExn
  HeapNoExn
  HeapExtern
  HeapNoExtern
  HeapType(Int)
}

/// Composite types are those composed from simpler types.
pub type CompositeType {
  Func(name: Option(String), params: List(ValueType), result: List(ValueType))
  Array(name: Option(String), item_type: FieldType)
  Struct(name: Option(String), field_types: List(FieldType))
}

/// Field types describe the components of aggregate types (arrays and
/// structs).
pub type FieldType {
  PackedType(name: Option(String), mutable: Mutability, packed_type: PackedType)
  ValueType(name: Option(String), mutable: Mutability, value_type: ValueType)
}

pub type SubType {
  SubOpen(super_types: List(Int), definition: CompositeType)
  SubFinal(super_types: List(Int), definition: CompositeType)
}

/// Indicates wheter a field is mutable.
pub type Mutability {
  Mutable
  Immutable
}

/// Packed types cannot exist as standalone values but can be fields.
pub type PackedType {
  I8
  I16
}

/// Labels keep track of the scope (block/frame).
type Label {
  Label(
    kind: LabelKind,
    stack_limit: Int,
    params: List(StackValueType),
    result: List(StackValueType),
    unreachable: Bool,
  )
}

type LabelKind {
  LabelInitializer
  LabelFunc
  LabelBlock
  LabelLoop
  LabelIf
  LabelElse
  LabelCatch
  LabelTryTable
}

type CallKind {
  DirectKind
  IndirectKind(table_index: Int)
  RefKind
}

pub type Catch {
  Catch(label_index: Int, tag_index: Int)
  CatchRef(label_index: Int, tag_index: Int)
  CatchAll(label_index: Int)
  CatchAllRef(label_index: Int)
}

/// WebAssembly instructions (code).
pub type Instruction {
  // Parametric instructions
  Nop
  Unreachable
  Drop
  Select(List(ValueType))
  //
  // Control instructions
  Block(block_type: BlockType)
  Loop(block_type: BlockType)
  If(block_type: BlockType)
  Else
  End
  Branch(label_index: Int)
  BranchIf(label_index: Int)
  BranchTable(label_indices: List(Int), default_label_index: Int)
  BranchOnNull(label_index: Int)
  BranchOnNonNull(label_index: Int)
  BranchOnCast(label_index: Int, from_ref_type: RefType, to_ref_type: RefType)
  BranchOnCastFail(
    label_index: Int,
    from_ref_type: RefType,
    to_ref_type: RefType,
  )
  Call(function_index: Int)
  CallRef(type_index: Int)
  CallIndirect(table_index: Int, type_index: Int)
  Return
  ReturnCall(function_index: Int)
  ReturnCallRef(type_index: Int)
  ReturnCallIndirect(table_index: Int, type_index: Int)
  Throw(tag_index: Int)
  ThrowRef
  TryTable(block_type: BlockType, catch: List(Catch))
  //
  // Reference instructions
  RefNull(heap_type: HeapType)
  RefFunc(function_index: Int)
  RefIsNull
  RefAsNonNull
  RefEq
  RefTest(ref_type: RefType)
  RefCast(ref_type: RefType)
  RefI31
  I31GetS
  I31GetU
  StructNew(type_index: Int)
  StructNewDefault(type_index: Int)
  StructGet(type_index: Int, field_index: Int)
  StructGetS(type_index: Int, field_index: Int)
  StructGetU(type_index: Int, field_index: Int)
  StructSet(type_index: Int, field_index: Int)
  ArrayNew(type_index: Int)
  ArrayNewDefault(type_index: Int)
  ArrayNewFixed(type_index: Int, size: Int)
  ArrayNewData(type_index: Int, data_index: Int)
  ArrayNewElem(type_index: Int, element_index: Int)
  ArrayGet(type_index: Int)
  ArrayGetS(type_index: Int)
  ArrayGetU(type_index: Int)
  ArraySet(type_index: Int)
  ArrayLen
  ArrayFill(type_index: Int)
  ArrayCopy(type_index: Int, source_type_index: Int)
  ArrayInitData(type_index: Int, data_index: Int)
  ArrayInitElem(type_index: Int, element_index: Int)
  AnyConvertExtern
  ExternConvertAny
  //
  // Variable instructions
  LocalGet(local_index: Int)
  LocalSet(local_index: Int)
  LocalTee(local_index: Int)
  GlobalGet(global_index: Int)
  GlobalSet(global_index: Int)
  //
  // Table instructions
  TableGet(table_index: Int)
  TableSet(table_index: Int)
  TableSize(table_index: Int)
  TableGrow(table_index: Int)
  TableFill(table_index: Int)
  TableCopy(table_index: Int, source_table_index: Int)
  TableInit(table_index: Int, element_index: Int)
  ElemDrop(element_index: Int)
  //
  // Memory instructions
  I32Load(memory_index: Int, offset: Int, align: Int)
  I64Load(memory_index: Int, offset: Int, align: Int)
  F32Load(memory_index: Int, offset: Int, align: Int)
  F64Load(memory_index: Int, offset: Int, align: Int)
  I32Load8S(memory_index: Int, offset: Int, align: Int)
  I32Load8U(memory_index: Int, offset: Int, align: Int)
  I32Load16S(memory_index: Int, offset: Int, align: Int)
  I32Load16U(memory_index: Int, offset: Int, align: Int)
  I64Load8S(memory_index: Int, offset: Int, align: Int)
  I64Load8U(memory_index: Int, offset: Int, align: Int)
  I64Load16S(memory_index: Int, offset: Int, align: Int)
  I64Load16U(memory_index: Int, offset: Int, align: Int)
  I64Load32S(memory_index: Int, offset: Int, align: Int)
  I64Load32U(memory_index: Int, offset: Int, align: Int)
  // TODO: vector load instructions
  I32Store(memory_index: Int, offset: Int, align: Int)
  I64Store(memory_index: Int, offset: Int, align: Int)
  F32Store(memory_index: Int, offset: Int, align: Int)
  F64Store(memory_index: Int, offset: Int, align: Int)
  I32Store8(memory_index: Int, offset: Int, align: Int)
  I32Store16(memory_index: Int, offset: Int, align: Int)
  I64Store8(memory_index: Int, offset: Int, align: Int)
  I64Store16(memory_index: Int, offset: Int, align: Int)
  I64Store32(memory_index: Int, offset: Int, align: Int)
  // TODO: vector store instructions
  MemorySize(memory_index: Int)
  MemoryGrow(memory_index: Int)
  MemoryFill(memory_index: Int)
  MemoryCopy(memory_index: Int, source_memory_index: Int)
  MemoryInit(memory_index: Int, data_index: Int)
  DataDrop(data_index: Int)
  //
  // Numeric instructions
  I32Const(value: Int32)
  I64Const(value: Int64)
  F32Const(value: WasmFloat)
  F64Const(value: WasmFloat)
  I32EqZ
  I32Eq
  I32NE
  I32LtS
  I32LtU
  I32GtS
  I32GtU
  I32LeS
  I32LeU
  I32GeS
  I32GeU
  I64EqZ
  I64Eq
  I64NE
  I64LtS
  I64LtU
  I64GtS
  I64GtU
  I64LeS
  I64LeU
  I64GeS
  I64GeU
  F32Eq
  F32NE
  F32Lt
  F32Gt
  F32Le
  F32Ge
  F64Eq
  F64NE
  F64Lt
  F64Gt
  F64Le
  F64Ge
  I32CntLZ
  I32CntTZ
  I32PopCnt
  I32Extend8S
  I32Extend16S
  I32Add
  I32Sub
  I32Mul
  I32DivS
  I32DivU
  I32RemS
  I32RemU
  I32And
  I32Or
  I32Xor
  I32ShL
  I32ShRS
  I32ShRU
  I32RotL
  I32RotR
  I64CntLZ
  I64CntTZ
  I64PopCnt
  I64Extend8S
  I64Extend16S
  I64Extend32S
  I64Add
  I64Sub
  I64Mul
  I64DivS
  I64DivU
  I64RemS
  I64RemU
  I64And
  I64Or
  I64Xor
  I64ShL
  I64ShRS
  I64ShRU
  I64RotL
  I64RotR
  F32Abs
  F32Neg
  F32Ceil
  F32Floor
  F32Trunc
  F32Nearest
  F32Sqrt
  F32Add
  F32Sub
  F32Mul
  F32Div
  F32Min
  F32Max
  F32CopySign
  F64Abs
  F64Neg
  F64Ceil
  F64Floor
  F64Trunc
  F64Nearest
  F64Sqrt
  F64Add
  F64Sub
  F64Mul
  F64Div
  F64Min
  F64Max
  F64CopySign
  I32WrapI64
  I32TruncF32S
  I32TruncF32U
  I32TruncF64S
  I32TruncF64U
  I32TruncSatF32S
  I32TruncSatF32U
  I32TruncSatF64S
  I32TruncSatF64U
  I64ExtendI32S
  I64ExtendI32U
  I64TruncF32S
  I64TruncF32U
  I64TruncF64S
  I64TruncF64U
  I64TruncSatF32S
  I64TruncSatF32U
  I64TruncSatF64S
  I64TruncSatF64U
  F32DemoteF64
  F32ConvertI32S
  F32ConvertI32U
  F32ConvertI64S
  F32ConvertI64U
  F64PromoteF32
  F64ConvertI32S
  F64ConvertI32U
  F64ConvertI64S
  F64ConvertI64U
  I32ReinterpretF32
  I64ReinterpretF64
  F32ReinterpretI32
  F64ReinterpretI64
  // TODO: conversions / truncations / etc.
  //
  // Vector instructions
  // TODO: vector instructions
}

/// BlockType represents the value produced by a block (or empty).
pub type BlockType {
  BlockEmpty
  BlockValue(ValueType)
  BlockTypeUse(type_index: Int)
}

// --------------------------------------------------------------------------- 
// WebAssembly module & code builders
// --------------------------------------------------------------------------- 

/// Creates a ModuleBuilder.
pub fn create_module_builder(name: Option(String)) -> ModuleBuilder {
  ModuleBuilder(
    name:,
    types: [],
    next_type_index: 0,
    functions: [],
    next_function_index: 0,
    tables: [],
    next_table_index: 0,
    memories: [],
    next_memory_index: 0,
    globals: [],
    next_global_index: 0,
    exports: [],
    start_function_index: None,
    elements: [],
    data: [],
    tags: [],
    next_tag_index: 0,
    def: def.new_context(),
  )
}

/// Get a type definition by index.
pub fn get_type_by_index(
  mb: ModuleBuilder,
  index: Int,
) -> Result(CompositeType, String) {
  get_sub_type_by_index(mb, index)
  |> result.map(strip_sub_type)
}

pub fn get_sub_type_by_index(
  mb: ModuleBuilder,
  index: Int,
) -> Result(SubType, String) {
  case index < mb.next_type_index {
    True -> get_type_by_index_loop(mb.types, mb.next_type_index - index)
    False -> Error("Type index out of bounds")
  }
}

fn get_type_by_index_loop(type_groups, index) -> Result(SubType, String) {
  case type_groups {
    [] -> Error("Could not get type by index")
    [group, ..rest] -> {
      let length = list.length(group)
      case length < index {
        True -> get_type_by_index_loop(rest, index - length)
        False ->
          list_index(group, length - index)
          |> result.replace_error("Could not get type by index")
      }
    }
  }
}

fn strip_sub_type(t: SubType) -> CompositeType {
  t.definition
}

fn list_index(lst: List(a), idx: Int) -> Result(a, Nil) {
  case lst, idx {
    [head, ..], 0 -> Ok(head)
    [_, ..tail], n if n > 0 -> list_index(tail, n - 1)
    _, _ -> Error(Nil)
  }
}

fn list_replace(lst: List(a), idx: Int, val: a) -> Result(List(a), Nil) {
  // TODO: tail recursive
  case lst, idx {
    [_head, ..tail], 0 -> Ok([val, ..tail])
    [head, ..tail], n if n > 0 ->
      list_replace(tail, n - 1, val)
      |> result.map(fn(new_tail) { [head, ..new_tail] })
    _, _ -> Error(Nil)
  }
}

/// Adds a type to the module.
///
/// Can be done any time before creating a function that uses it.
pub fn add_type(
  mb: ModuleBuilder,
  t: CompositeType,
) -> Result(#(ModuleBuilder, Int), String) {
  add_sub_type(mb, SubFinal([], t))
}

/// Adds a sub-type to the module
///
/// Can be done any time before creating a function that uses it.
pub fn add_sub_type(
  mb: ModuleBuilder,
  t: SubType,
) -> Result(#(ModuleBuilder, Int), String) {
  use #(mb, indices) <- result.map(add_sub_type_group(mb, [t]))
  let assert [index] = indices
  #(mb, index)
}

/// Adds a type recursion group to the module.
///
/// Can be done any time before creating a function that uses it.
pub fn add_type_group(
  mb: ModuleBuilder,
  group: List(CompositeType),
) -> Result(#(ModuleBuilder, List(Int)), String) {
  let group = list.map(group, fn(t) { SubFinal([], t) })
  add_sub_type_group(mb, group)
}

/// Adds a type recursion group with subtypes to the module.
///
/// Can be done any time before creating a function that uses it.
pub fn add_sub_type_group(
  mb: ModuleBuilder,
  group: List(SubType),
) -> Result(#(ModuleBuilder, List(Int)), String) {
  // Check for references to undefined types
  let referenced_types =
    list.flat_map(group, fn(t) {
      case t.definition {
        Array(item_type:, ..) -> [unpack_packed_field(item_type)]
        Func(params:, result:, ..) -> list.append(result, params)
        Struct(field_types:, ..) -> list.map(field_types, unpack_packed_field)
      }
      |> list.append(
        t.super_types |> list.map(fn(i) { Ref(NonNull(HeapType(i))) }),
      )
    })
  // TODO: additional sub-type validation - no recursion
  // TODO: this is now likely irrelevant given check from wasm/def!
  use _ <- result.try(ensure_types_are_defined(
    referenced_types,
    mb.next_type_index + list.length(group),
  ))

  let rec = list.map(group, roll_sub_type(mb, _))
  use def <- result.map(
    def.add_rec_group(mb.def, rec)
    |> result.replace_error("Invalid recursive type group"),
  )

  #(
    ModuleBuilder(
      ..mb,
      types: [group, ..mb.types],
      next_type_index: mb.next_type_index + list.length(group),
      def:,
    ),
    list.reverse(int.range(
      mb.next_type_index,
      mb.next_type_index + list.length(group),
      [],
      list.prepend,
    )),
  )
}

fn roll_sub_type(mb: ModuleBuilder, st: SubType) -> def.SubType {
  let super_types = list.map(st.super_types, roll_type_index(mb, _))
  let definition = roll_composite_type(mb, st.definition)
  case st {
    SubOpen(..) -> def.SubOpen(super_types:, definition:)
    SubFinal(..) -> def.SubFinal(super_types:, definition:)
  }
}

fn roll_composite_type(
  mb: ModuleBuilder,
  ct: CompositeType,
) -> def.CompositeType {
  case ct {
    Func(name: _, params:, result:) ->
      def.Func(
        list.map(params, roll_value_type(mb, _)),
        list.map(result, roll_value_type(mb, _)),
      )
    Array(name: _, item_type:) -> def.Array(roll_field_type(mb, item_type))
    Struct(name: _, field_types:) ->
      def.Struct(list.map(field_types, roll_field_type(mb, _)))
  }
}

fn roll_field_type(mb: ModuleBuilder, ft: FieldType) -> def.FieldType {
  let mutable = case ft.mutable {
    Mutable -> def.Mutable
    Immutable -> def.Immutable
  }
  case ft {
    PackedType(packed_type:, ..) ->
      def.PackedType(mutable:, packed_type: case packed_type {
        I8 -> def.I8
        I16 -> def.I16
      })
    ValueType(value_type:, ..) ->
      def.ValueType(mutable:, value_type: roll_value_type(mb, value_type))
  }
}

fn roll_value_type(mb: ModuleBuilder, vt: ValueType) -> def.ValueType {
  case vt {
    I32 -> def.I32
    I64 -> def.I64
    F32 -> def.F32
    F64 -> def.F64
    V128 -> def.V128
    Ref(NonNull(heap_type:)) ->
      def.Ref(def.NonNull(roll_heap_type(mb, heap_type)))
    Ref(Nullable(heap_type:)) ->
      def.Ref(def.Nullable(roll_heap_type(mb, heap_type)))
  }
}

fn roll_heap_type(mb: ModuleBuilder, ht: HeapType) -> def.HeapType {
  case ht {
    HeapFunc -> def.HeapFunc
    HeapNoFunc -> def.HeapNoFunc
    HeapExtern -> def.HeapExtern
    HeapNoExtern -> def.HeapNoExtern
    HeapAny -> def.HeapAny
    HeapEq -> def.HeapEq
    HeapI31 -> def.HeapI31
    HeapStruct -> def.HeapStruct
    HeapArray -> def.HeapArray
    HeapNone -> def.HeapNone
    HeapType(idx) -> def.HeapDef(roll_type_index(mb, idx))
    HeapExn -> def.HeapExn
    HeapNoExn -> def.HeapNoExn
  }
}

fn roll_type_index(mb: ModuleBuilder, idx: Int) -> def.DefType {
  case def.get_def_type(mb.def, idx) {
    Ok(def) -> def
    Error(Nil) -> def.DefType(rec: -1, proj: idx - mb.next_type_index)
  }
}

fn ensure_types_are_defined(
  value_types: List(ValueType),
  num_types: Int,
) -> Result(Nil, String) {
  list.filter_map(value_types, fn(value_type) {
    case value_type {
      Ref(NonNull(HeapType(index))) | Ref(Nullable(HeapType(index))) ->
        Ok(index)
      _ -> Error(Nil)
    }
  })
  |> list.try_fold(Nil, fn(_, index) {
    case index < num_types {
      True -> Ok(Nil)
      False -> Error("Type $" <> int.to_string(index) <> " not defined")
    }
  })
}

fn get_type(fb: CodeBuilder, type_index: Int) {
  get_type_by_index(fb.module_builder, type_index)
}

fn expect_func(
  fb: CodeBuilder,
  type_index: Int,
) -> Result(#(List(ValueType), List(ValueType)), String) {
  use type_ <- result.try(get_type(fb, type_index))
  case type_ {
    Func(params:, result:, ..) -> Ok(#(params, result))
    Array(..) | Struct(..) ->
      Error("Type $" <> int.to_string(type_index) <> " is not func")
  }
}

/// Update a CodeBuilder with a newer instance of the `ModuleBuilder`.
/// For example, this can be used to register elements created later.
pub fn update_code_builder(
  cb: CodeBuilder,
  mb: ModuleBuilder,
) -> Result(CodeBuilder, String) {
  // TODO: sanity checks
  Ok(CodeBuilder(..cb, module_builder: mb))
}

/// Register a function placeholder with the `ModuleBuilder` and create a
/// CodeBuilder for it.
///
/// Multiple function implementations can be generated in parallel, to be
/// finalized into the `ModuleBuilder` when ready.
pub fn create_function_builder(
  mb: ModuleBuilder,
  signature: FunctionSignature,
) -> Result(#(ModuleBuilder, CodeBuilder), String) {
  use #(mb, builders) <- result.map(create_function_builders(mb, [signature]))
  let assert [fb] = builders
  #(mb, fb)
}

/// Register function placeholders for a group of potentially mutually
/// recursive functions in the `ModuleBuilder` and create a `CodeBuilder` for
/// each.
///
/// Multiple function implementations can be generated in parallel, to be
/// finalized into the `ModuleBuilder` when ready.
pub fn create_function_builders(
  mb: ModuleBuilder,
  signatures: List(FunctionSignature),
) -> Result(#(ModuleBuilder, List(CodeBuilder)), String) {
  // Resolve the types and ensure they are func
  use extended_signatures <- result.try(
    list.try_map(signatures, fn(signature) {
      get_type_by_index(mb, signature.type_index)
      |> result.try(fn(t) {
        case t {
          Func(params:, result:, ..) -> Ok(#(signature, params, result))
          _ ->
            Error(
              "Type $"
              <> int.to_string(signature.type_index)
              <> " is not a func",
            )
        }
      })
    }),
  )
  // Pre-register the functions
  let #(mb, funcs) =
    list.map_fold(extended_signatures, mb, fn(mb, extended_signature) {
      let #(signature, params, result) = extended_signature
      let function_index = mb.next_function_index
      #(
        ModuleBuilder(
          ..mb,
          functions: [
            FunctionMissing(
              signature.type_index,
              signature.name,
              option_deepen(signature.param_names, params),
            ),
            ..mb.functions
          ],
          next_function_index: function_index + 1,
        ),
        #(function_index, signature, params, result),
      )
    })
  // Create the builders, aware of all functions in the group
  list.try_map(funcs, fn(func) {
    let #(
      function_index,
      FunctionSignature(type_index:, name:, param_names:),
      params,
      result,
    ) = func
    create_code_builder(
      mb,
      BuildFunction(function_index:, type_index:, name:),
      params,
      option_deepen(param_names, params),
      result,
    )
  })
  |> result.map(fn(builders) { #(mb, builders) })
}

/// Import a function.
pub fn import_function(
  mb: ModuleBuilder,
  type_index: Int,
  name: Option(String),
  from: ImportSource,
) -> Result(ModuleBuilder, String) {
  use <- bool.guard(
    case list.first(mb.functions) {
      Error(Nil) -> False
      Ok(FunctionImport(..)) -> False
      Ok(_) -> True
    },
    Error("Function imports must occur before implementations"),
  )
  case get_type_by_index(mb, type_index) {
    Ok(Func(..)) -> {
      Ok(
        ModuleBuilder(
          ..mb,
          functions: [FunctionImport(type_index:, name:, from:), ..mb.functions],
          next_function_index: mb.next_function_index + 1,
        ),
      )
    }
    _ -> Error("Type $" <> int.to_string(type_index) <> " is not a func")
  }
}

fn option_deepen(
  maybe_list: Option(List(a)),
  ref_list: List(b),
) -> List(Option(a)) {
  case maybe_list {
    None -> list.map(ref_list, fn(_) { None })
    Some(items) -> list.map(items, Some)
  }
}

fn get_function(
  fb: CodeBuilder,
  function_index: Int,
) -> Result(FunctionDefinition, String) {
  get_function_by_index(fb.module_builder, function_index)
}

/// Add a global to the `ModuleBuilder`.
///
/// Can be done any time before creating a function that uses it.
///
/// NOTE: the names sub-section for global names is not part of the current
/// draft specification. Omit global names if you do not want to emit this
/// sub-section.
pub fn create_global_builder(
  mb: ModuleBuilder,
  name: Option(String),
  mutable: Mutability,
  value_type: ValueType,
) -> Result(#(ModuleBuilder, CodeBuilder), String) {
  use _ <- result.try(ensure_types_are_defined([value_type], mb.next_type_index))
  let global = GlobalMissing(name:, mutable:, value_type:)
  let module_builder =
    ModuleBuilder(
      ..mb,
      globals: [global, ..mb.globals],
      next_global_index: mb.next_global_index + 1,
    )
  create_code_builder(
    module_builder,
    BuildGlobal(
      global_index: mb.next_global_index,
      name:,
      mutable:,
      value_type:,
    ),
    [],
    [],
    [value_type],
  )
  |> result.map(fn(builder) { #(module_builder, builder) })
}

/// Import a global.
///
/// NOTE: the names sub-section for global names is not part of the current
/// draft specification. Omit global names if you do not want to emit this
/// sub-section.
pub fn import_global(
  mb: ModuleBuilder,
  name: Option(String),
  mutable: Mutability,
  value_type: ValueType,
  from: ImportSource,
) -> Result(ModuleBuilder, String) {
  use <- bool.guard(
    case list.first(mb.globals) {
      Error(Nil) -> False
      Ok(GlobalImport(..)) -> False
      Ok(_) -> True
    },
    Error("Global imports must occur before initializers"),
  )
  use _ <- result.map(ensure_types_are_defined([value_type], mb.next_type_index))
  let global = GlobalImport(name:, mutable:, value_type:, from:)
  ModuleBuilder(
    ..mb,
    globals: [global, ..mb.globals],
    next_global_index: mb.next_global_index + 1,
  )
}

/// Import a tag.
pub fn import_tag(
  mb: ModuleBuilder,
  type_index: Int,
  from: ImportSource,
) -> Result(ModuleBuilder, String) {
  use <- bool.guard(
    case list.first(mb.tags) {
      Error(Nil) -> False
      Ok(TagImport(..)) -> False
      Ok(_) -> True
    },
    Error("Tag imports must occur before tag declarations"),
  )
  check_tag(mb, type_index)
  |> result.replace(
    ModuleBuilder(
      ..mb,
      tags: [TagImport(type_index:, from:), ..mb.tags],
      next_tag_index: mb.next_tag_index + 1,
    ),
  )
}

/// Import a table.
pub fn import_table(
  mb: ModuleBuilder,
  address_type: AddressType,
  limits: Limits,
  ref_type: RefType,
  from: ImportSource,
) -> Result(ModuleBuilder, String) {
  let value_type = Ref(ref_type)
  use _ <- result.map(ensure_types_are_defined([value_type], mb.next_type_index))
  let table = TableImport(address_type:, limits:, ref_type:, from:)
  ModuleBuilder(
    ..mb,
    tables: [table, ..mb.tables],
    next_table_index: mb.next_table_index + 1,
  )
}

/// Add a table with default initialization to the `ModuleBuilder`.
pub fn add_table_default(
  mb: ModuleBuilder,
  address_type: AddressType,
  limits: Limits,
  heap_type: HeapType,
) -> Result(ModuleBuilder, String) {
  let ref_type = Nullable(heap_type)
  let value_type = Ref(ref_type)
  use _ <- result.map(ensure_types_are_defined([value_type], mb.next_type_index))
  let table = TableDefault(address_type:, limits:, ref_type:)
  ModuleBuilder(
    ..mb,
    tables: [table, ..mb.tables],
    next_table_index: mb.next_table_index + 1,
  )
}

/// Add a table with initialization expression to the `ModuleBuilder`.
pub fn create_table_builder(
  mb: ModuleBuilder,
  address_type: AddressType,
  limits: Limits,
  ref_type: RefType,
) -> Result(CodeBuilder, String) {
  let value_type = Ref(ref_type)
  use _ <- result.try(ensure_types_are_defined([value_type], mb.next_type_index))
  create_code_builder(
    mb,
    BuildTable(address_type:, limits:, ref_type:),
    [],
    [],
    [value_type],
  )
}

pub fn finalize_table(
  mb: ModuleBuilder,
  cb: CodeBuilder,
) -> Result(ModuleBuilder, String) {
  case cb.builds, cb.label_stack {
    BuildTable(address_type:, limits:, ref_type:), [] -> {
      let offset = list.reverse(cb.code)
      let table =
        TableInitialization(address_type:, limits:, ref_type:, offset:)
      Ok(
        ModuleBuilder(
          ..mb,
          tables: [table, ..mb.tables],
          next_table_index: mb.next_table_index + 1,
        ),
      )
    }
    BuildActiveDataOffset(..), _ -> Error("Initializer incomplete")
    _, _ -> Error("CodeBuilder does not build a memory offset for active table")
  }
}

fn create_code_builder(
  module_builder,
  builds,
  params,
  param_names,
  result,
) -> Result(CodeBuilder, String) {
  let top_label = case builds {
    BuildFunction(..) ->
      Label(
        LabelFunc,
        0,
        list.map(params, Known),
        list.map(result, Known),
        False,
      )
    BuildGlobal(..)
    | BuildTable(..)
    | BuildActiveDataOffset(..)
    | BuildActiveElementOffsetExpr(..)
    | BuildActiveElementOffsetIdx(..)
    | BuildElementInitializer ->
      Label(
        LabelInitializer,
        0,
        list.map(params, Known),
        list.map(result, Known),
        False,
      )
  }
  case list.length(params) == list.length(param_names) {
    False -> Error("param_names must have same length as params")
    True ->
      Ok(
        CodeBuilder(
          module_builder:,
          builds:,
          params:,
          result:,
          locals: [],
          local_names: list.reverse(param_names),
          next_local_index: list.length(params),
          code: [],
          value_stack: [],
          label_stack: [top_label],
        ),
      )
  }
}

fn get_global(fb: CodeBuilder, global_index) {
  get_global_by_index(fb.module_builder, global_index)
}

fn get_data(fb: CodeBuilder, data_index) {
  get_data_by_index(fb.module_builder, data_index)
}

fn get_table(fb: CodeBuilder, table_index) {
  get_table_by_index(fb.module_builder, table_index)
}

fn get_element(fb: CodeBuilder, element_index) {
  get_element_by_index(fb.module_builder, element_index)
}

fn get_tag(fb: CodeBuilder, tag_index) {
  get_tag_by_index(fb.module_builder, tag_index)
}

/// Mark something for export.
pub fn add_export(
  mb: ModuleBuilder,
  export: Export,
) -> Result(ModuleBuilder, String) {
  case export {
    ExportFunction(function_index:, ..) ->
      get_function_by_index(mb, function_index) |> result.replace(Nil)
    ExportGlobal(global_index:, ..) ->
      get_global_by_index(mb, global_index) |> result.replace(Nil)
    ExportTable(table_index:, ..) ->
      get_table_by_index(mb, table_index) |> result.replace(Nil)
    ExportMemory(memory_index:, ..) ->
      get_memory_by_index(mb, memory_index) |> result.replace(Nil)
    ExportTag(tag_index:, ..) ->
      get_tag_by_index(mb, tag_index) |> result.replace(Nil)
  }
  |> result.replace(ModuleBuilder(..mb, exports: [export, ..mb.exports]))
}

/// Add an instruction to the `CodeBuilder`.
///
/// Validates the stack contains the value types the instruction requires.
pub fn add_instruction(
  fb: CodeBuilder,
  instr: Instruction,
) -> Result(CodeBuilder, String) {
  // Retrieve the top label
  use top_label <- result.try(case fb.label_stack {
    [] -> Error("Attempted to add instruction to ended function")
    [head, ..] -> Ok(head)
  })
  // If we're building an initializer, check that the expression is constant.
  use _ <- result.try(case fb.builds {
    BuildFunction(..) -> Ok(Nil)
    BuildGlobal(..)
    | BuildTable(..)
    | BuildActiveDataOffset(..)
    | BuildActiveElementOffsetExpr(..)
    | BuildActiveElementOffsetIdx(..)
    | BuildElementInitializer -> {
      case instr {
        I32Const(_)
        | I64Const(_)
        | F32Const(_)
        | F64Const(_)
        | RefNull(_)
        | RefI31
        | RefFunc(_)
        | StructNew(_)
        | StructNewDefault(_)
        | ArrayNew(_)
        | ArrayNewDefault(_)
        | ArrayNewFixed(_, _)
        | AnyConvertExtern
        | ExternConvertAny
        | I32Add
        | I32Sub
        | I32Mul
        | I64Add
        | I64Sub
        | I64Mul
        | End -> Ok(Nil)
        GlobalGet(index) -> {
          case fb.builds, get_global(fb, index) {
            BuildGlobal(global_index:, ..), Ok(global)
              if global.mutable == Immutable
            ->
              case index < global_index {
                True -> Ok(Nil)
                False ->
                  Error("Global initializers may only get preceding globals")
              }
            _, Ok(global) if global.mutable == Immutable -> Ok(Nil)
            _, Error(_) ->
              Error(
                "Global index " <> int.to_string(index) <> " does not exist",
              )
            _, Ok(_) -> Error("Initializers may only get const globals")
          }
        }
        _ -> Error("Only constant expressions are allowed in initializers")
      }
    }
  })
  case instr {
    Unreachable -> unreachable(fb)
    Nop -> Ok(fb)
    Block(block_type) | Loop(block_type) | If(block_type) -> {
      use #(params, result) <- result.try(block_type_sig(fb, block_type))
      use #(fb, label_kind) <- result.try(case instr {
        Block(_) -> Ok(#(fb, LabelBlock))
        Loop(_) -> Ok(#(fb, LabelLoop))
        _ -> {
          use #(fb, _popped) <- result.map(pop_one(fb, Known(I32)))
          #(fb, LabelIf)
        }
      })
      let params = list.map(params, Known)
      use #(fb, _) <- result.map(pop_many(fb, list.reverse(params)))
      CodeBuilder(..fb, label_stack: [
        Label(
          label_kind,
          list.length(fb.value_stack),
          params,
          list.map(result, Known),
          False,
        ),
        ..fb.label_stack
      ])
      |> push_many(params)
    }
    Else -> {
      use new_label <- result.try(case top_label {
        Label(kind: LabelIf, ..) ->
          Ok(Label(..top_label, kind: LabelElse, unreachable: False))
        _ -> Error("Else must follow If")
      })
      pop_label(fb)
      |> result.map(fn(fb) {
        CodeBuilder(..fb, label_stack: [new_label, ..fb.label_stack])
      })
      |> result.map(push_many(_, new_label.params))
    }
    Branch(label_index) -> {
      use lblt <- result.try(label_types(fb, label_index))
      use #(fb, _popped) <- result.try(pop_many(fb, lblt))
      unreachable(fb)
    }
    BranchIf(label_index) -> {
      use lblt <- result.try(label_types(fb, label_index))
      use #(fb, _popped) <- result.try(pop_one(fb, Known(I32)))
      use #(fb, _popped) <- result.map(pop_many(fb, lblt))
      push_many(fb, lblt)
    }
    BranchTable(label_indices:, default_label_index:) -> {
      use #(fb, _) <- result.try(pop_one(fb, Known(I32)))
      use lblt <- result.try(label_types(fb, default_label_index))
      let arity = list.length(lblt)
      use _ <- result.try(
        list.try_fold(label_indices, Nil, fn(_, i) {
          use lblt <- result.try(label_types(fb, i))
          case list.length(lblt) == arity {
            True -> pop_many(fb, lblt) |> result.replace(Nil)
            False ->
              Error(
                "Label $"
                <> int.to_string(i)
                <> " arity does not equal that of label $"
                <> int.to_string(default_label_index),
              )
          }
        }),
      )
      use #(fb, _popped) <- result.try(pop_many(fb, lblt))
      unreachable(fb)
    }
    BranchOnNull(label_index) -> {
      use lblt <- result.try(label_types(fb, label_index))
      use #(fb, popped) <- result.try(pop_one(fb, Unknown))
      use vt <- result.try(case popped {
        Known(Ref(rt)) -> Ok(Known(Ref(NonNull(rt.heap_type))))
        Known(t) ->
          Error(
            "Expected (ref null *) at depth 0 but got "
            <> value_type_to_string(t),
          )
        Unknown -> Ok(Unknown)
      })
      use #(fb, _popped) <- result.map(pop_many(fb, lblt))
      let fb = push_many(fb, lblt)
      push_one(fb, vt)
    }
    BranchOnNonNull(label_index) -> {
      use lblt <- result.try(label_types(fb, label_index))
      use #(fb, popped) <- result.try(pop_one(fb, Unknown))
      // TODO: can we do this more elegantly with match_*?
      use fb <- result.try(case popped {
        Known(Ref(rt)) -> Ok(push_one(fb, Known(Ref(NonNull(rt.heap_type)))))
        Known(t) ->
          Error(
            "Expected (ref null *) at depth 0 but got "
            <> value_type_to_string(t),
          )
        Unknown -> Ok(push_one(fb, Unknown))
      })
      use #(fb, _popped) <- result.map(pop_many(fb, lblt))
      push_many(fb, lblt)
    }
    BranchOnCast(label_index:, from_ref_type:, to_ref_type:) -> {
      // TODO: validate ref types?
      use lblt <- result.try(label_types(fb, label_index))
      // pop rt1
      use #(fb, _) <- result.try(pop_one(fb, Known(Ref(from_ref_type))))
      // push rt2
      let fb = push_one(fb, Known(Ref(to_ref_type)))
      // pop what the label expects
      use #(fb, _) <- result.try(pop_many(fb, lblt))
      // push the label types back
      let fb = push_many(fb, lblt)
      // replace rt1 by rt1 \ rt2
      // TODO: this differs from the WASM spec appendix, but I suspect it is incorrect
      // (it seems to have rt1 and rt2 swapped for the final 2 statements)
      use #(fb, _) <- result.map(pop_one(fb, Known(Ref(from_ref_type))))
      let ref_type = diff_ref_types(from_ref_type, to_ref_type)
      push_one(fb, Known(Ref(ref_type)))
    }
    BranchOnCastFail(label_index:, from_ref_type:, to_ref_type:) -> {
      // TODO: validate ref types?
      use lblt <- result.try(label_types(fb, label_index))
      // pop rt1
      use #(fb, _) <- result.try(pop_one(fb, Known(Ref(from_ref_type))))
      // push rt1 \ rt2
      let ref_type = diff_ref_types(from_ref_type, to_ref_type)
      let fb = push_one(fb, Known(Ref(ref_type)))
      // pop what the label expects
      use #(fb, _) <- result.try(pop_many(fb, lblt))
      // push the label types back
      let fb = push_many(fb, lblt)
      // replace rt1 by rt2
      use #(fb, _) <- result.map(pop_one(fb, Known(Ref(from_ref_type))))
      push_one(fb, Known(Ref(to_ref_type)))
    }
    Return -> {
      use branch_to <- result.try(bottom_label(fb))
      // the outer label cannot be a loop, so branch_to.result is safe
      use #(fb, _popped) <- result.try(pop_many(
        fb,
        list.reverse(branch_to.result),
      ))
      unreachable(fb)
    }
    Call(index)
    | CallIndirect(type_index: index, ..)
    | CallRef(index)
    | ReturnCall(index)
    | ReturnCallIndirect(type_index: index, ..)
    | ReturnCallRef(index) -> {
      let #(is_return, kind) = case instr {
        Call(_) -> #(False, DirectKind)
        CallIndirect(table_index:, ..) -> #(False, IndirectKind(table_index:))
        CallRef(_) -> #(False, RefKind)
        ReturnCall(_) -> #(True, DirectKind)
        ReturnCallIndirect(table_index:, ..) -> #(
          True,
          IndirectKind(table_index:),
        )
        _ -> #(True, RefKind)
      }
      case kind {
        DirectKind ->
          get_function(fb, index)
          |> result.map(fn(fd) { fd.type_index })
        IndirectKind(table_index:) -> {
          use table <- result.try(get_table(fb, table_index))
          use _ <- result.map(match_ref_types(
            fb.module_builder,
            table.ref_type,
            Nullable(HeapFunc),
          ))
          index
        }
        RefKind -> Ok(index)
      }
      |> result.try(expect_func(fb, _))
      |> result.try(fn(t) {
        let #(params, result) = t
        let to_pop = case kind {
          DirectKind -> list.reverse(params)
          IndirectKind(_) -> [I32, ..list.reverse(params)]
          RefKind -> [Ref(Nullable(HeapType(index))), ..list.reverse(params)]
        }
        pop_push_known(fb, to_pop, result)
      })
      |> result.try(fn(fb) {
        case is_return {
          True -> {
            use branch_to <- result.try(bottom_label(fb))
            // the outer label cannot be a loop, so aaaaaaaaaaresult is safe
            use #(fb, _popped) <- result.try(pop_many(
              fb,
              list.reverse(branch_to.result),
            ))
            unreachable(fb)
          }
          False -> Ok(fb)
        }
      })
    }
    Throw(tag_index:) -> {
      use tag <- result.try(get_tag(fb, tag_index))
      // the constraint that results == [] was already checked when adding the tag
      use #(params, _results) <- result.try(expect_func(fb, tag.type_index))
      use fb <- result.try(pop_push_known(fb, list.reverse(params), []))
      unreachable(fb)
    }
    ThrowRef -> {
      use fb <- result.try(pop_push_known(fb, [Ref(Nullable(HeapExn))], []))
      unreachable(fb)
    }
    TryTable(block_type:, catch:) -> {
      // TODO: there's a lot of duplication here with Block/Loop/If
      use #(params, results) <- result.try(block_type_sig(fb, block_type))
      let params = list.map(params, Known)
      let results = list.map(results, Known)
      use #(fb, _popped) <- result.try(pop_many(fb, params))
      use fb <- result.map(
        list.try_fold(catch, fb, fn(fb, handler) {
          use lblt <- result.try(label_types(fb, handler.label_index))
          let fb =
            CodeBuilder(..fb, label_stack: [
              Label(
                LabelCatch,
                list.length(fb.value_stack),
                [],
                // TODO: yuck
                list.reverse(lblt),
                False,
              ),
              ..fb.label_stack
            ])
          case handler {
            Catch(tag_index:, ..) -> {
              use tag <- result.try(get_tag(fb, tag_index))
              use #(params, _result) <- result.map(expect_func(
                fb,
                tag.type_index,
              ))
              push_many(fb, list.map(params, Known))
            }
            CatchRef(tag_index:, ..) -> {
              use tag <- result.try(get_tag(fb, tag_index))
              use #(params, _result) <- result.map(expect_func(
                fb,
                tag.type_index,
              ))
              push_many(fb, list.map(params, Known))
              |> push_one(Known(Ref(Nullable(HeapExn))))
            }
            CatchAll(..) -> Ok(fb)
            CatchAllRef(..) -> Ok(push_one(fb, Known(Ref(Nullable(HeapExn)))))
          }
          |> result.try(pop_label)
        }),
      )
      CodeBuilder(..fb, label_stack: [
        Label(
          LabelTryTable,
          list.length(fb.value_stack),
          params,
          results,
          False,
        ),
        ..fb.label_stack
      ])
      |> push_many(list.reverse(params))
    }
    End -> {
      case top_label {
        Label(kind: LabelIf, result: [], ..) -> Ok(fb)
        Label(kind: LabelIf, ..) ->
          Error("Implicit else does not produce a result")
        _ -> Ok(fb)
      }
      |> result.try(pop_label)
      |> result.map(push_many(_, top_label.result))
    }
    Drop -> {
      use #(fb, _popped) <- result.map(pop_one(fb, Unknown))
      fb
    }
    Select([]) -> {
      use #(fb, popped) <- result.try(
        pop_many(fb, [Known(I32), Unknown, Unknown]),
      )
      case popped {
        [Known(a), Known(b), _]
          if a == b
          && { a == I32 || a == I64 || a == F32 || a == F64 || a == V128 }
        -> Ok(push_one(fb, Known(a)))
        [Unknown, Known(a), _]
          | [Known(a), Unknown, _]
          if { a == I32 || a == I64 || a == F32 || a == F64 || a == V128 }
        -> Ok(push_one(fb, Known(a)))
        [Unknown, Unknown, _] -> Ok(push_one(fb, Unknown))
        _ -> Error("Expected [t t i32] on the stack")
      }
    }
    Select([value_type]) ->
      pop_push_known(fb, [I32, value_type, value_type], [value_type])
    Select(_) -> Error("Select is currently valid with length 0 or 1 types")
    RefNull(heap_type) -> pop_push_known(fb, [], [Ref(Nullable(heap_type))])
    RefFunc(function_index) ->
      get_function(fb, function_index)
      |> result.map(fn(fd) { HeapType(fd.type_index) })
      |> result.try(fn(ht) { pop_push_known(fb, [], [Ref(NonNull(ht))]) })
    RefIsNull -> pop_push_known(fb, [Ref(Nullable(HeapAny))], [I32])
    RefAsNonNull -> {
      use #(fb, popped) <- result.try(pop_one(fb, Unknown))
      case popped {
        Known(Ref(Nullable(ht))) -> Ok(push_one(fb, Known(Ref(NonNull(ht)))))
        Known(t) ->
          Error(
            "Expected (ref null *) at depth 0 but got "
            <> value_type_to_string(t),
          )
        Unknown -> Ok(push_one(fb, Unknown))
      }
    }
    RefEq ->
      pop_push_known(fb, [Ref(Nullable(HeapAny)), Ref(Nullable(HeapAny))], [I32])
    RefTest(ref_type) | RefCast(ref_type) -> {
      let result = case instr {
        RefTest(_) -> Known(I32)
        _ -> Known(Ref(ref_type))
      }
      use #(fb, popped) <- result.try(pop_one(fb, Unknown))
      case popped {
        Known(t) ->
          case value_type_subtype_of(fb, is: Ref(ref_type), of: t) {
            True -> Ok(push_one(fb, result))
            False ->
              Error(
                "Expected a supertype of "
                <> value_type_to_string(Ref(ref_type))
                <> " at depth 0 but got "
                <> value_type_to_string(t),
              )
          }
        Unknown -> Ok(push_one(fb, result))
      }
    }
    StructNew(type_index) -> {
      get_type(fb, type_index)
      |> result.try(unpack_struct_fields(_, type_index))
      |> result.try(pop_push_known(fb, _, [Ref(NonNull(HeapType(type_index)))]))
    }
    StructNewDefault(type_index) -> {
      get_type(fb, type_index)
      |> result.try(unpack_struct_fields(_, type_index))
      |> result.try(fn(fields) {
        case list.all(fields, value_type_is_defaultable) {
          True -> pop_push_known(fb, [], [Ref(NonNull(HeapType(type_index)))])
          False ->
            Error(
              "Struct type $"
              <> int.to_string(type_index)
              <> " has non-defaultable fields",
            )
        }
      })
    }
    StructGet(type_index, field_index)
    | StructGetS(type_index, field_index)
    | StructGetU(type_index, field_index) -> {
      use st <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_struct_field_type(st, type_index, field_index))
      use ft <- result.try(case is_packed_get(instr), pt {
        False, PackedType(..) ->
          Error("struct.get not applicable to packed fields")
        False, ValueType(value_type:, ..) -> Ok(value_type)
        True, PackedType(..) -> Ok(I32)
        True, ValueType(..) ->
          Error("struct.get_[s|u] not applicable to value types")
      })
      pop_push_known(fb, [Ref(Nullable(HeapType(type_index)))], [ft])
    }
    StructSet(type_index, field_index) -> {
      use st <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_struct_field_type(st, type_index, field_index))
      use ft <- result.try(case pt {
        PackedType(mutable: Immutable, ..)
        | ValueType(mutable: Immutable, ..) ->
          Error("struct.set on immutable field")
        PackedType(mutable: Mutable, ..) -> Ok(I32)
        ValueType(mutable: Mutable, value_type:, ..) -> Ok(value_type)
      })
      pop_push_known(fb, [ft, Ref(Nullable(HeapType(type_index)))], [])
    }
    ArrayNew(type_index) -> {
      use at <- result.try(get_type(fb, type_index))
      use it <- result.try(unpack_array_item_type(at, type_index))
      pop_push_known(fb, [I32, it], [Ref(NonNull(HeapType(type_index)))])
    }
    ArrayNewDefault(type_index) -> {
      use at <- result.try(get_type(fb, type_index))
      use _ <- result.try(unpack_array_item_type(at, type_index))
      pop_push_known(fb, [I32], [Ref(NonNull(HeapType(type_index)))])
    }
    ArrayNewFixed(type_index:, size:) -> {
      use at <- result.try(get_type(fb, type_index))
      use it <- result.try(unpack_array_item_type(at, type_index))
      pop_push_known(fb, list.repeat(it, size), [
        Ref(NonNull(HeapType(type_index))),
      ])
    }
    ArrayNewElem(type_index:, element_index:) -> {
      use at <- result.try(get_type(fb, type_index))
      use it <- result.try(unpack_array_item_type(at, type_index))
      use item_ref_type <- result.try(case it {
        Ref(ref_type) -> Ok(ref_type)
        _ -> Error("array.new_elem requires fieldtype to be ref")
      })
      use elem <- result.try(get_element(fb, element_index))
      use _ <- result.try(match_ref_types(
        fb.module_builder,
        elem.ref_type,
        item_ref_type,
      ))
      pop_push_known(fb, [I32, I32], [Ref(NonNull(HeapType(type_index)))])
    }
    ArrayNewData(type_index:, data_index:) -> {
      use at <- result.try(get_type(fb, type_index))
      use it <- result.try(unpack_array_item_type(at, type_index))
      use _ <- result.try(case it {
        I32 | F32 | I64 | F64 | V128 -> Ok(Nil)
        _ -> Error("array.new_data requires fieldtype to be numeric or vector")
      })
      use _ <- result.try(get_data(fb, data_index))
      pop_push_known(fb, [I32, I32], [Ref(NonNull(HeapType(type_index)))])
    }
    ArrayGet(type_index) | ArrayGetS(type_index) | ArrayGetU(type_index) -> {
      use at <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_array_item_type(at, type_index))
      use it <- result.try(case is_packed_get(instr), pt {
        False, PackedType(..) ->
          Error("array.get not applicable to packed fields")
        False, ValueType(value_type:, ..) -> Ok(value_type)
        True, PackedType(..) -> Ok(I32)
        True, ValueType(..) ->
          Error("array.get_[s|u] not applicable to value types")
      })
      pop_push_known(fb, [I32, Ref(Nullable(HeapType(type_index)))], [it])
    }
    ArraySet(type_index) -> {
      use at <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_array_item_type(at, type_index))
      use <- bool.guard(
        pt.mutable != Mutable,
        Error("array.set on an immutable array"),
      )
      use it <- result.try(unpack_array_item_type(at, type_index))
      pop_push_known(fb, [it, I32, Ref(Nullable(HeapType(type_index)))], [])
    }
    ArrayLen -> pop_push_known(fb, [Ref(Nullable(HeapArray))], [I32])
    ArrayFill(type_index:) -> {
      use at <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_array_item_type(at, type_index))
      use <- bool.guard(
        pt.mutable != Mutable,
        Error("array.fill on an immutable array"),
      )
      use it <- result.try(unpack_array_item_type(at, type_index))
      pop_push_known(
        fb,
        [I32, it, I32, Ref(Nullable(HeapType(type_index)))],
        [],
      )
    }
    ArrayCopy(type_index:, source_type_index:) -> {
      use at1 <- result.try(get_type(fb, type_index))
      use pt1 <- result.try(get_array_item_type(at1, type_index))
      use <- bool.guard(
        pt1.mutable != Mutable,
        Error("array.copy on an immutable array"),
      )
      use at2 <- result.try(get_type(fb, source_type_index))
      use pt2 <- result.try(get_array_item_type(at2, type_index))
      use _ <- result.try(match_storage_types(fb.module_builder, pt1, pt2))
      pop_push_known(
        fb,
        [
          I32,
          I32,
          Ref(Nullable(HeapType(source_type_index))),
          I32,
          Ref(Nullable(HeapType(type_index))),
        ],
        [],
      )
    }
    ArrayInitElem(type_index:, element_index:) -> {
      use at <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_array_item_type(at, type_index))
      use <- bool.guard(
        pt.mutable != Mutable,
        Error("array.init_elem on an immutable array"),
      )
      use it <- result.try(unpack_array_item_type(at, type_index))
      use item_ref_type <- result.try(case it {
        Ref(ref_type) -> Ok(ref_type)
        _ -> Error("array.init_elem requires fieldtype to be ref")
      })
      use elem <- result.try(get_element(fb, element_index))
      use _ <- result.try(match_ref_types(
        fb.module_builder,
        elem.ref_type,
        item_ref_type,
      ))
      pop_push_known(
        fb,
        [I32, I32, I32, Ref(Nullable(HeapType(type_index)))],
        [],
      )
    }
    ArrayInitData(type_index:, data_index:) -> {
      use at <- result.try(get_type(fb, type_index))
      use pt <- result.try(get_array_item_type(at, type_index))
      use <- bool.guard(
        pt.mutable != Mutable,
        Error("array.init_data on an immutable array"),
      )
      use it <- result.try(unpack_array_item_type(at, type_index))
      use _ <- result.try(case it {
        I32 | F32 | I64 | F64 | V128 -> Ok(Nil)
        _ -> Error("array.init_data requires fieldtype to be numeric or vector")
      })
      use _ <- result.try(get_data(fb, data_index))
      pop_push_known(
        fb,
        [I32, I32, I32, Ref(Nullable(HeapType(type_index)))],
        [],
      )
    }
    RefI31 -> pop_push_known(fb, [I32], [Ref(NonNull(HeapI31))])
    I31GetS -> pop_push_known(fb, [Ref(Nullable(HeapI31))], [I32])
    I31GetU -> pop_push_known(fb, [Ref(Nullable(HeapI31))], [I32])
    AnyConvertExtern -> {
      use #(fb, val) <- result.map(pop_one(fb, Known(Ref(Nullable(HeapExtern)))))
      let val = case val {
        Known(Ref(Nullable(_))) -> Nullable(HeapAny)
        Known(Ref(NonNull(_))) -> NonNull(HeapAny)
        _ -> NonNull(HeapAny)
      }
      push_one(fb, Known(Ref(val)))
    }
    ExternConvertAny -> {
      use #(fb, val) <- result.map(pop_one(fb, Known(Ref(Nullable(HeapAny)))))
      let val = case val {
        Known(Ref(Nullable(_))) -> Nullable(HeapExtern)
        Known(Ref(NonNull(_))) -> NonNull(HeapExtern)
        _ -> NonNull(HeapExtern)
      }
      push_one(fb, Known(Ref(val)))
    }
    LocalGet(local_index) ->
      get_local(fb, local_index)
      |> result.try(fn(t) { pop_push_known(fb, [], [t]) })
    LocalSet(local_index) ->
      get_local(fb, local_index)
      |> result.try(fn(t) { pop_push_known(fb, [t], []) })
    LocalTee(local_index) ->
      get_local(fb, local_index)
      |> result.try(fn(t) { pop_push_known(fb, [t], [t]) })
    GlobalGet(global_index) ->
      get_global(fb, global_index)
      |> result.try(fn(g) { pop_push_known(fb, [], [g.value_type]) })
    GlobalSet(global_index) ->
      get_global(fb, global_index)
      |> result.try(fn(g) {
        case g.mutable {
          Mutable -> Ok(g.value_type)
          Immutable -> Error("global.set on an immutable global")
        }
      })
      |> result.try(fn(t) { pop_push_known(fb, [t], []) })
    TableGet(table_index) ->
      get_table(fb, table_index)
      |> result.try(fn(t) {
        pop_push_known(fb, [address_to_value_type(t.address_type)], [
          Ref(t.ref_type),
        ])
      })
    TableSet(table_index) ->
      get_table(fb, table_index)
      |> result.try(fn(t) {
        pop_push_known(
          fb,
          [Ref(t.ref_type), address_to_value_type(t.address_type)],
          [],
        )
      })
    TableSize(table_index) ->
      get_table(fb, table_index)
      |> result.try(fn(t) {
        pop_push_known(fb, [], [address_to_value_type(t.address_type)])
      })
    TableGrow(table_index) ->
      get_table(fb, table_index)
      |> result.try(fn(t) {
        let at = address_to_value_type(t.address_type)
        pop_push_known(fb, [at, Ref(t.ref_type)], [at])
      })
    TableFill(table_index) ->
      get_table(fb, table_index)
      |> result.try(fn(t) {
        let at = address_to_value_type(t.address_type)
        pop_push_known(fb, [at, Ref(t.ref_type), at], [])
      })
    TableCopy(table_index, source_table_index) -> {
      use dst <- result.try(get_table(fb, table_index))
      let at1 = address_to_value_type(dst.address_type)
      use src <- result.try(get_table(fb, source_table_index))
      let at2 = address_to_value_type(src.address_type)
      let at =
        address_to_value_type(address_type_min(
          dst.address_type,
          src.address_type,
        ))
      use _ <- result.try(match_ref_types(
        fb.module_builder,
        src.ref_type,
        dst.ref_type,
      ))
      pop_push_known(fb, [at, at2, at1], [])
    }
    TableInit(table_index, element_index) -> {
      use dst <- result.try(get_table(fb, table_index))
      let at = address_to_value_type(dst.address_type)
      use src <- result.try(get_element(fb, element_index))
      use _ <- result.try(match_ref_types(
        fb.module_builder,
        src.ref_type,
        dst.ref_type,
      ))
      pop_push_known(fb, [I32, I32, at], [])
    }
    ElemDrop(element_index) ->
      get_element(fb, element_index)
      |> result.map(fn(_) { fb })
    I32Load(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I32]) })
    I64Load(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 64, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    F32Load(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [F32]) })
    F64Load(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 64, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [F64]) })
    I32Load8S(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 8, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I32]) })
    I32Load8U(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 8, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I32]) })
    I32Load16S(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 16, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I32]) })
    I32Load16U(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 16, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I32]) })
    I64Load8S(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 8, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    I64Load8U(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 8, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    I64Load16S(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 16, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    I64Load16U(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 16, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    I64Load32S(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    I64Load32U(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [at], [I64]) })
    I32Store(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I32, at], []) })
    I64Store(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 64, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I64, at], []) })
    F32Store(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [F32, at], []) })
    F64Store(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 64, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [F64, at], []) })
    I32Store8(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 8, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I32, at], []) })
    I32Store16(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 16, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I32, at], []) })
    I64Store8(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 8, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I64, at], []) })
    I64Store16(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 16, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I64, at], []) })
    I64Store32(memory_index, offset, align) ->
      validate_memargs(fb, memory_index, 32, offset, align)
      |> result.try(fn(at) { pop_push_known(fb, [I64, at], []) })
    MemorySize(memory_index) -> {
      use mem <- result.map(get_memory(fb, memory_index))
      push_one(fb, Known(address_to_value_type(mem.address_type)))
    }
    MemoryGrow(memory_index) -> {
      use mem <- result.try(get_memory(fb, memory_index))
      let at = address_to_value_type(mem.address_type)
      pop_push_known(fb, [at], [at])
    }
    MemoryFill(memory_index) -> {
      use mem <- result.try(get_memory(fb, memory_index))
      let at = address_to_value_type(mem.address_type)
      pop_push_known(fb, [at, I32, at], [])
    }
    MemoryCopy(memory_index, source_memory_index) -> {
      use mem1 <- result.try(get_memory(fb, memory_index))
      use mem2 <- result.try(get_memory(fb, source_memory_index))
      let at1 = address_to_value_type(mem1.address_type)
      let at2 = address_to_value_type(mem2.address_type)
      let at =
        address_to_value_type(address_type_min(
          mem1.address_type,
          mem2.address_type,
        ))
      pop_push_known(fb, [at, at2, at1], [])
    }
    MemoryInit(memory_index:, data_index:) -> {
      use mem <- result.try(get_memory(fb, memory_index))
      use _data <- result.try(get_data(fb, data_index))
      let at = address_to_value_type(mem.address_type)
      pop_push_known(fb, [I32, I32, at], [])
    }
    DataDrop(data_index) -> get_data(fb, data_index) |> result.replace(fb)
    I32Const(_) -> pop_push_known(fb, [], [I32])
    I64Const(_) -> pop_push_known(fb, [], [I64])
    F32Const(_) -> pop_push_known(fb, [], [F32])
    F64Const(_) -> pop_push_known(fb, [], [F64])
    I32EqZ -> pop_push_known(fb, [I32], [I32])
    I32Eq
    | I32NE
    | I32LtS
    | I32LtU
    | I32GtS
    | I32GtU
    | I32LeS
    | I32LeU
    | I32GeS
    | I32GeU -> pop_push_known(fb, [I32, I32], [I32])
    I64EqZ -> pop_push_known(fb, [I64], [I32])
    I64Eq
    | I64NE
    | I64LtS
    | I64LtU
    | I64GtS
    | I64GtU
    | I64LeS
    | I64LeU
    | I64GeS
    | I64GeU -> pop_push_known(fb, [I64, I64], [I32])
    F32Eq | F32NE | F32Lt | F32Gt | F32Le | F32Ge ->
      pop_push_known(fb, [F32, F32], [I32])
    F64Eq | F64NE | F64Lt | F64Gt | F64Le | F64Ge ->
      pop_push_known(fb, [F64, F64], [I32])
    I32CntLZ | I32CntTZ | I32PopCnt -> pop_push_known(fb, [I32], [I32])
    I32Extend8S | I32Extend16S -> pop_push_known(fb, [I32], [I32])
    I32Add
    | I32Sub
    | I32Mul
    | I32DivS
    | I32DivU
    | I32RemS
    | I32RemU
    | I32And
    | I32Or
    | I32Xor
    | I32ShL
    | I32ShRS
    | I32ShRU
    | I32RotL
    | I32RotR -> pop_push_known(fb, [I32, I32], [I32])
    I64CntLZ | I64CntTZ | I64PopCnt -> pop_push_known(fb, [I64], [I64])
    I64Extend8S | I64Extend16S | I64Extend32S ->
      pop_push_known(fb, [I64], [I64])
    I64Add
    | I64Sub
    | I64Mul
    | I64DivS
    | I64DivU
    | I64RemS
    | I64RemU
    | I64And
    | I64Or
    | I64Xor
    | I64ShL
    | I64ShRS
    | I64ShRU
    | I64RotL
    | I64RotR -> pop_push_known(fb, [I64, I64], [I64])
    F32Abs | F32Neg | F32Ceil | F32Floor | F32Trunc | F32Nearest | F32Sqrt ->
      pop_push_known(fb, [F32], [F32])
    F32Add | F32Sub | F32Mul | F32Div | F32Min | F32Max | F32CopySign ->
      pop_push_known(fb, [F32, F32], [F32])
    F64Abs | F64Neg | F64Ceil | F64Floor | F64Trunc | F64Nearest | F64Sqrt ->
      pop_push_known(fb, [F64], [F64])
    F64Add | F64Sub | F64Mul | F64Div | F64Min | F64Max | F64CopySign ->
      pop_push_known(fb, [F64, F64], [F64])
    I32WrapI64 -> pop_push_known(fb, [I64], [I32])
    I32TruncF32S | I32TruncF32U -> pop_push_known(fb, [F32], [I32])
    I32TruncF64S | I32TruncF64U -> pop_push_known(fb, [F64], [I32])
    I32TruncSatF32S | I32TruncSatF32U -> pop_push_known(fb, [F32], [I32])
    I32TruncSatF64S | I32TruncSatF64U -> pop_push_known(fb, [F64], [I32])
    I64ExtendI32S | I64ExtendI32U -> pop_push_known(fb, [I32], [I64])
    I64TruncF32S | I64TruncF32U -> pop_push_known(fb, [F32], [I64])
    I64TruncF64S | I64TruncF64U -> pop_push_known(fb, [F64], [I64])
    I64TruncSatF32S | I64TruncSatF32U -> pop_push_known(fb, [F32], [I64])
    I64TruncSatF64S | I64TruncSatF64U -> pop_push_known(fb, [F64], [I64])
    F32DemoteF64 -> pop_push_known(fb, [F64], [F32])
    F32ConvertI32S | F32ConvertI32U -> pop_push_known(fb, [I32], [F32])
    F32ConvertI64S | F32ConvertI64U -> pop_push_known(fb, [I64], [F32])
    F64PromoteF32 -> pop_push_known(fb, [F32], [F64])
    F64ConvertI32S | F64ConvertI32U -> pop_push_known(fb, [I32], [F64])
    F64ConvertI64S | F64ConvertI64U -> pop_push_known(fb, [I64], [F64])
    I32ReinterpretF32 -> pop_push_known(fb, [F32], [I32])
    I64ReinterpretF64 -> pop_push_known(fb, [F64], [I64])
    F32ReinterpretI32 -> pop_push_known(fb, [I32], [F32])
    F64ReinterpretI64 -> pop_push_known(fb, [I64], [F64])
  }
  |> result.map(fn(fb) { CodeBuilder(..fb, code: [instr, ..fb.code]) })
}

fn block_type_sig(
  fb: CodeBuilder,
  block_type: BlockType,
) -> Result(#(List(ValueType), List(ValueType)), String) {
  case block_type {
    BlockEmpty -> Ok(#([], []))
    BlockValue(v) -> Ok(#([], [v]))
    BlockTypeUse(type_idx) -> expect_func(fb, type_idx)
  }
}

fn address_type_min(at1: AddressType, at2: AddressType) -> AddressType {
  case at1, at2 {
    Address64, Address64 -> Address64
    _, _ -> Address32
  }
}

/// Whether ft1 matches ft2. This is *not* symmetric.
fn match_storage_types(
  mb: ModuleBuilder,
  ft1: FieldType,
  ft2: FieldType,
) -> Result(Nil, String) {
  case ft1, ft2 {
    PackedType(packed_type: pt1, ..), PackedType(packed_type: pt2, ..) ->
      match_packed_types(pt1, pt2)
    ValueType(value_type: vt1, ..), ValueType(value_type: vt2, ..) ->
      match_value_types(mb, vt1, vt2)
    ValueType(..), PackedType(..) ->
      Error("Mismatched storage types: value type vs packed type")
    PackedType(..), ValueType(..) ->
      Error("Mismatched storage types: packed type vs value type")
  }
}

/// Whether pt1 matches pt2.
fn match_packed_types(pt1: PackedType, pt2: PackedType) -> Result(Nil, String) {
  case pt1 == pt2 {
    True -> Ok(Nil)
    False ->
      Error(
        "Mismatched storage types: "
        <> packed_type_to_string(pt1)
        <> " vs "
        <> packed_type_to_string(pt2),
      )
  }
}

/// Whether vt1 matches vt2. This is *not* symmetric.
fn match_value_types(
  mb: ModuleBuilder,
  vt1: ValueType,
  vt2: ValueType,
) -> Result(Nil, String) {
  case vt1, vt2 {
    I32, I32 | I64, I64 | F32, F32 | F64, F64 | V128, V128 -> Ok(Nil)
    Ref(rt1), Ref(rt2) -> match_ref_types(mb, rt1, rt2)
    _, _ ->
      Error(
        "Mismatched value types: "
        <> value_type_to_string(vt1)
        <> " vs "
        <> value_type_to_string(vt2),
      )
  }
}

/// Whether rt1 matches rt2. This is *not* symmetric.
fn match_ref_types(
  mb: ModuleBuilder,
  rt1: RefType,
  rt2: RefType,
) -> Result(Nil, String) {
  case rt1, rt2 {
    NonNull(ht1), NonNull(ht2)
    | NonNull(ht1), Nullable(ht2)
    | Nullable(ht1), Nullable(ht2)
    -> match_heap_types(mb, ht1, ht2)
    _, _ ->
      Error("Mismatched reference types: type 1 is nullable while type 2 isn't")
  }
}

/// The difference rt1 \ rt2.
fn diff_ref_types(rt1: RefType, rt2: RefType) -> RefType {
  case rt1, rt2 {
    NonNull(ht1), Nullable(_) -> NonNull(ht1)
    Nullable(ht1), Nullable(_) -> NonNull(ht1)
    _, NonNull(_) -> rt1
  }
}

/// Whether ht1 matches ht2. This is *not* symmetric.
fn match_heap_types(
  mb: ModuleBuilder,
  ht1: HeapType,
  ht2: HeapType,
) -> Result(Nil, String) {
  let err =
    Error(
      "Mismatched heap types: "
      <> heap_type_to_string(ht1)
      <> " vs "
      <> heap_type_to_string(ht2),
    )
  use <- bool.guard(ht1 == ht2, Ok(Nil))
  case ht1, ht2 {
    HeapEq, HeapAny
    | HeapI31, HeapEq
    | HeapStruct, HeapEq
    | HeapArray, HeapEq
    | HeapI31, HeapAny
    | HeapStruct, HeapAny
    | HeapArray, HeapAny
    -> Ok(Nil)
    HeapNone, _ -> match_heap_types(mb, ht2, HeapAny)
    HeapNoFunc, _ -> match_heap_types(mb, ht2, HeapFunc)
    HeapNoExtern, _ -> match_heap_types(mb, ht2, HeapExtern)
    HeapType(i1), HeapType(i2) -> {
      match_nominal_types(mb, i1, i2)
    }
    HeapType(i1), _ -> {
      let assert Ok(t1) = get_type_by_index(mb, i1)
      case t1 {
        Func(..) -> match_heap_types(mb, HeapFunc, ht2)
        Array(..) -> match_heap_types(mb, HeapArray, ht2)
        Struct(..) -> match_heap_types(mb, HeapStruct, ht2)
      }
    }
    _, _ -> err
  }
}

/// Whether it1 matches it2. This is *not* symmetric.
fn match_nominal_types(
  mb: ModuleBuilder,
  i1: Int,
  i2: Int,
) -> Result(Nil, String) {
  let assert Ok(d1) = def.get_def_type(mb.def, i1)
  let assert Ok(d2) = def.get_def_type(mb.def, i2)
  match_defined_types(mb, d1, d2)
  |> result.map_error(fn(_) {
    let assert Ok(ct1) = get_type_by_index(mb, i1)
    let assert Ok(ct2) = get_type_by_index(mb, i2)
    "Mismatched defined types "
    <> composite_type_to_string(ct1)
    <> " vs "
    <> composite_type_to_string(ct2)
  })
}

/// Whether d1 matches d2. This is *not* symmetric.
fn match_defined_types(
  mb: ModuleBuilder,
  d1: def.DefType,
  d2: def.DefType,
) -> Result(Nil, Nil) {
  use <- bool.guard(d1 == d2, Ok(Nil))
  let assert Ok(u1) = def.unroll(mb.def, d1)
  case result.values(list.map(u1.super_types, match_defined_types(mb, _, d2))) {
    [] -> {
      Error(Nil)
    }
    _ -> Ok(Nil)
  }
}

fn label_types(
  fb: CodeBuilder,
  label_index: Int,
) -> Result(List(StackValueType), String) {
  use label <- result.map(label_by_index(fb, label_index))
  case label.kind {
    LabelLoop -> label.params
    _ -> list.reverse(label.result)
  }
}

fn label_by_index(fb: CodeBuilder, label_index: Int) -> Result(Label, String) {
  list_index(fb.label_stack, label_index)
  |> result.replace_error("Too few labels on the stack")
}

fn unreachable(fb: CodeBuilder) -> Result(CodeBuilder, String) {
  case fb.label_stack {
    [top, ..rest] -> {
      Ok(
        CodeBuilder(
          ..fb,
          label_stack: [Label(..top, unreachable: True), ..rest],
          value_stack: list.drop(
            fb.value_stack,
            list.length(fb.value_stack) - top.stack_limit,
          ),
        ),
      )
    }
    [] -> Error("Label stack is empty")
  }
}

fn get_local(fb: CodeBuilder, local_index: Int) -> Result(ValueType, String) {
  let n_params = list.length(fb.params)
  // params are considered locals too
  case n_params > local_index {
    True -> list_index(fb.params, local_index)
    False -> {
      // locals are indexed in reverse
      let local_index =
        { list.length(fb.locals) - 1 } - { local_index - n_params }
      case local_index >= 0 {
        True -> list_index(fb.locals, local_index)
        False -> Error(Nil)
      }
    }
  }
  |> result.replace_error(
    "Local index " <> int.to_string(local_index) <> " does not exist",
  )
}

fn get_memory(
  fb: CodeBuilder,
  memory_index: Int,
) -> Result(MemoryDefinition, String) {
  get_memory_by_index(fb.module_builder, memory_index)
}

fn validate_memargs(
  fb: CodeBuilder,
  memory_index: Int,
  bit_width: Int,
  offset: Int,
  align: Int,
) -> Result(ValueType, String) {
  use mem <- result.try(get_memory(fb, memory_index))
  let #(ret, max, max_name) = case mem.address_type {
    Address32 -> #(I32, int32_u_max, "int32_u_max")
    Address64 -> #(I64, int64_u_max, "int64_u_max")
  }
  case int.bitwise_shift_left(1, align) <= bit_width / 8, offset <= max {
    False, _ -> Error("2^{align} may not exceed {bit_width}/8")
    _, False -> Error("offset may not exceed " <> max_name)
    _, _ -> Ok(ret)
  }
}

fn address_to_value_type(at: AddressType) -> ValueType {
  case at {
    Address32 -> I32
    Address64 -> I64
  }
}

fn pop_one(
  fb: CodeBuilder,
  expected: StackValueType,
) -> Result(#(CodeBuilder, StackValueType), String) {
  use label <- result.try(top_label(fb))
  let available = list.length(fb.value_stack) - label.stack_limit
  use #(fb, actual) <- result.try(
    case available, label.unreachable, fb.value_stack {
      n, _, [sv, ..rest] if n > 0 ->
        Ok(#(CodeBuilder(..fb, value_stack: rest), sv))
      _, True, _ -> Ok(#(fb, Unknown))
      _, _, _ -> Error("Too few values on the stack")
    },
  )
  case expected, actual {
    Known(exp), Known(act) ->
      match_value_types(fb.module_builder, act, exp)
      |> result.replace(#(fb, actual))
      |> result.replace_error(
        "Expected "
        <> value_type_to_string(exp)
        <> " at height "
        <> int.to_string(available - 1)
        <> " but got "
        <> value_type_to_string(act),
      )
    Unknown, _ | _, Unknown -> Ok(#(fb, actual))
  }
}

fn pop_many(fb, expected) {
  list.try_fold(expected, #(fb, []), fn(acc, expected) {
    let #(fb, popped) = acc
    use #(fb, actual) <- result.map(pop_one(fb, expected))
    #(fb, [actual, ..popped])
  })
}

fn push_one(fb, val) {
  CodeBuilder(..fb, value_stack: [val, ..fb.value_stack])
}

fn push_many(fb, vals) {
  CodeBuilder(..fb, value_stack: list.fold(vals, fb.value_stack, list.prepend))
}

fn pop_push_known(
  fb: CodeBuilder,
  pop: List(ValueType),
  push: List(ValueType),
) {
  pop_push(fb, list.map(pop, Known), list.map(push, Known))
}

fn pop_push(
  fb: CodeBuilder,
  to_pop: List(StackValueType),
  to_push: List(StackValueType),
) {
  use #(fb, _popped) <- result.map(pop_many(fb, to_pop))
  push_many(fb, to_push)
}

fn pop_label(fb: CodeBuilder) -> Result(CodeBuilder, String) {
  case fb.label_stack {
    [label, ..rest] -> {
      use #(fb, _popped) <- result.try(pop_many(fb, list.reverse(label.result)))
      case list.length(fb.value_stack) == label.stack_limit {
        True -> Ok(CodeBuilder(..fb, label_stack: rest))
        False -> Error("Too many values on the stack")
      }
    }
    [] -> Error("Label stack is empty")
  }
}

fn value_type_subtype_of(
  fb: CodeBuilder,
  is sub: ValueType,
  of sup: ValueType,
) -> Bool {
  case sub, sup {
    Ref(NonNull(sub_ht)), Ref(Nullable(sup_ht))
    | Ref(NonNull(sub_ht)), Ref(NonNull(sup_ht))
    | Ref(Nullable(sub_ht)), Ref(Nullable(sup_ht))
    -> heap_type_subtype_of(fb, sub_ht, sup_ht)
    Ref(Nullable(_)), Ref(NonNull(_)) -> False
    _, _ -> sub == sup
  }
}

fn heap_type_subtype_of(
  fb: CodeBuilder,
  is sub: HeapType,
  of sup: HeapType,
) -> Bool {
  case sub, sup {
    _, _ if sub == sup -> True
    _, HeapAny -> True
    HeapType(i), HeapType(j) -> concrete_type_subtype_of(fb, i, j)
    HeapType(i), HeapArray ->
      get_type(fb, i)
      |> result.map(is_array)
      |> result.unwrap(False)
    HeapType(i), HeapEq ->
      get_type(fb, i)
      |> result.replace(True)
      |> result.unwrap(False)
    HeapArray, HeapEq
    | HeapFunc, HeapEq
    | HeapI31, HeapEq
    | HeapStruct, HeapEq
    | HeapNone, HeapEq
    -> True
    HeapType(i), HeapFunc ->
      get_type(fb, i)
      |> result.map(is_func)
      |> result.unwrap(False)
    HeapType(i), HeapStruct ->
      get_type(fb, i)
      |> result.map(is_struct)
      |> result.unwrap(False)
    HeapNoExtern, HeapExtern -> True
    HeapNoFunc, HeapFunc -> True
    HeapNoFunc, HeapType(i) ->
      get_type(fb, i)
      |> result.map(is_func)
      |> result.unwrap(False)
    HeapNone, HeapArray | HeapNone, HeapFunc | HeapNone, HeapStruct -> True
    HeapNone, HeapType(i) ->
      get_type(fb, i)
      |> result.replace(True)
      |> result.unwrap(False)
    _, _ -> False
  }
}

fn concrete_type_subtype_of(cb: CodeBuilder, is sub: Int, of sup: Int) -> Bool {
  use <- bool.guard(when: sub == sup, return: True)
  case get_sub_type_by_index(cb.module_builder, sub) {
    Ok(sub) -> list.any(sub.super_types, concrete_type_subtype_of(cb, _, sup))
    _ -> False
  }
}

fn is_array(t: CompositeType) -> Bool {
  case t {
    Array(..) -> True
    _ -> False
  }
}

fn is_struct(t: CompositeType) -> Bool {
  case t {
    Struct(..) -> True
    _ -> False
  }
}

fn is_func(t: CompositeType) -> Bool {
  case t {
    Func(..) -> True
    _ -> False
  }
}

fn top_label(fb: CodeBuilder) -> Result(Label, String) {
  case fb.label_stack {
    [top_label, ..] -> Ok(top_label)
    [] -> Error("Label stack is empty")
  }
}

fn bottom_label(fb: CodeBuilder) -> Result(Label, String) {
  list.last(fb.label_stack)
  |> result.replace_error("Label stack is empty")
}

fn is_packed_get(instr: Instruction) -> Bool {
  case instr {
    StructGetS(..) | StructGetU(..) | ArrayGetS(..) | ArrayGetU(..) -> True
    _ -> False
  }
}

fn unpack_struct_fields(
  ct: CompositeType,
  type_index: Int,
) -> Result(List(ValueType), String) {
  case ct {
    Struct(field_types:, ..) ->
      Ok(list.map(field_types, unpack_packed_field) |> list.reverse)
    _ -> Error("Type $" <> int.to_string(type_index) <> " is not a struct")
  }
}

fn unpack_array_item_type(
  ct: CompositeType,
  type_index: Int,
) -> Result(ValueType, String) {
  get_array_item_type(ct, type_index)
  |> result.map(unpack_packed_field)
}

fn get_struct_field_type(
  ct: CompositeType,
  type_index: Int,
  field_index: Int,
) -> Result(FieldType, String) {
  case ct {
    Struct(field_types:, ..) ->
      list_index(field_types, field_index)
      |> result.replace_error(
        "Struct type $"
        <> int.to_string(type_index)
        <> " does not have field index "
        <> int.to_string(field_index),
      )
    _ -> Error("Type $" <> int.to_string(type_index) <> " is not a struct")
  }
}

fn get_array_item_type(
  ct: CompositeType,
  type_index: Int,
) -> Result(FieldType, String) {
  case ct {
    Array(item_type:, ..) -> Ok(item_type)
    _ -> Error("Type $" <> int.to_string(type_index) <> " is not an array")
  }
}

fn unpack_packed_field(ft: FieldType) -> ValueType {
  case ft {
    PackedType(..) -> I32
    ValueType(value_type:, ..) -> value_type
  }
}

fn value_type_is_defaultable(vt: ValueType) -> Bool {
  case vt {
    F32 -> True
    F64 -> True
    I32 -> True
    I64 -> True
    Ref(Nullable(_)) -> True
    Ref(NonNull(_)) -> False
    V128 -> True
  }
}

fn value_type_to_string(t: ValueType) {
  case t {
    I32 -> "i32"
    I64 -> "i64"
    F32 -> "f32"
    F64 -> "f64"
    V128 -> "v128"
    Ref(Nullable(ht)) -> "(ref null " <> heap_type_to_string(ht) <> ")"
    Ref(NonNull(ht)) -> "(ref " <> heap_type_to_string(ht) <> ")"
  }
}

fn heap_type_to_string(t: HeapType) {
  case t {
    HeapAny -> "any"
    HeapArray -> "array"
    HeapEq -> "eq"
    HeapExtern -> "extern"
    HeapFunc -> "func"
    HeapI31 -> "i31"
    HeapNoExtern -> "noextern"
    HeapNoFunc -> "nofunc"
    HeapNone -> "none"
    HeapStruct -> "struct"
    HeapType(idx) -> int.to_string(idx)
    HeapExn -> "exn"
    HeapNoExn -> "noexn"
  }
}

fn field_type_to_string(ft: FieldType) {
  let st = case ft {
    PackedType(packed_type: pt, ..) -> packed_type_to_string(pt)
    ValueType(value_type: vt, ..) -> value_type_to_string(vt)
  }
  case ft.mutable {
    Mutable -> "(mut " <> st <> ")"
    Immutable -> st
  }
}

fn packed_type_to_string(pt: PackedType) -> String {
  case pt {
    I8 -> "i8"
    I16 -> "i16"
  }
}

fn composite_type_to_string(ct: CompositeType) -> String {
  case ct {
    Func(name: _, params:, result:) ->
      [
        ["(func"],
        list.map(params, fn(param) {
          "(param " <> value_type_to_string(param) <> ")"
        }),
        list.map(result, fn(result) {
          "(result " <> value_type_to_string(result) <> ")"
        }),
      ]
      |> list.flatten
      |> string.join(" ")
      <> ")"
    Array(name: _, item_type:) ->
      "(array " <> field_type_to_string(item_type) <> ")"
    Struct(name: _, field_types:) ->
      [
        "(struct",
        ..list.map(field_types, fn(field) {
          "(field " <> field_type_to_string(field) <> ")"
        })
      ]
      |> string.join(" ")
      <> ")"
  }
}

/// Add a local to the `CodeBuilder`.
///
/// Can be done any time before the local is used.
pub fn add_local(
  fb: CodeBuilder,
  t: ValueType,
  name: Option(String),
) -> Result(#(CodeBuilder, Int), String) {
  use _ <- result.map(ensure_types_are_defined(
    [t],
    fb.module_builder.next_type_index,
  ))
  #(
    CodeBuilder(
      ..fb,
      locals: [t, ..fb.locals],
      local_names: [name, ..fb.local_names],
      next_local_index: fb.next_local_index + 1,
    ),
    fb.next_local_index,
  )
}

/// Complete the `CodeBuilder` and replace the corresponding placeholder in
/// `ModuleBuilder` by the validated function code.
pub fn finalize_function(
  mb: ModuleBuilder,
  fb: CodeBuilder,
) -> Result(ModuleBuilder, String) {
  case fb.builds, fb.label_stack {
    BuildFunction(function_index:, type_index:, name:), [] ->
      list_replace(
        mb.functions,
        mb.next_function_index - function_index - 1,
        FunctionImplementation(
          type_index:,
          name:,
          local_names: list.reverse(fb.local_names),
          locals: list.reverse(fb.locals),
          code: list.reverse(fb.code),
        ),
      )
      |> result.replace_error(
        "No function at index " <> int.to_string(function_index),
      )
      |> result.map(fn(functions) { ModuleBuilder(..mb, functions:) })
    BuildFunction(..), _ -> Error("Function incomplete")
    _, _ -> Error("CodeBuilder does not build a function")
  }
}

/// Complete the `CodeBuilder` and replace the corresponding placeholder in
/// `ModuleBuilder` by the validated global initalization code.
pub fn finalize_global(
  mb: ModuleBuilder,
  fb: CodeBuilder,
) -> Result(ModuleBuilder, String) {
  case fb.builds, fb.label_stack {
    BuildGlobal(global_index:, name:, mutable:, value_type:), [] ->
      list_replace(
        mb.globals,
        mb.next_global_index - global_index - 1,
        GlobalInitialization(
          name:,
          mutable:,
          value_type:,
          code: list.reverse(fb.code),
        ),
      )
      |> result.replace_error(
        "No global at index " <> int.to_string(global_index),
      )
      |> result.map(fn(globals) { ModuleBuilder(..mb, globals:) })
    BuildGlobal(..), _ -> Error("Initializer incomplete")
    _, _ -> Error("CodeBuilder does not build a global")
  }
}

/// Get the build type for a CodeBuilder.
pub fn builds(cb: CodeBuilder) -> BuildType {
  cb.builds
}

/// Get a function definition by index.
pub fn get_function_by_index(
  mb: ModuleBuilder,
  function_index: Int,
) -> Result(FunctionDefinition, String) {
  list_index(mb.functions, mb.next_function_index - function_index - 1)
  |> result.replace_error(
    "Function index " <> int.to_string(function_index) <> " does not exist",
  )
}

/// Get a memory definition by index.
///
/// Currently, at most one memory can exist.
pub fn get_memory_by_index(
  mb: ModuleBuilder,
  memory_index: Int,
) -> Result(MemoryDefinition, String) {
  list_index(mb.memories, { mb.next_memory_index - 1 } - memory_index)
  |> result.replace_error(
    "Memory index " <> int.to_string(memory_index) <> " does not exist",
  )
}

/// Get a global definition by index.
pub fn get_global_by_index(
  mb: ModuleBuilder,
  global_index: Int,
) -> Result(GlobalDefinition, String) {
  list_index(mb.globals, { mb.next_global_index - 1 } - global_index)
  |> result.replace_error(
    "Global index " <> int.to_string(global_index) <> " does not exist",
  )
}

/// Get a table definition by index.
pub fn get_table_by_index(
  mb: ModuleBuilder,
  table_index: Int,
) -> Result(TableDefinition, String) {
  list_index(mb.tables, { mb.next_table_index - 1 } - table_index)
  |> result.replace_error(
    "Table index " <> int.to_string(table_index) <> " does not exist",
  )
}

/// Get an element definition by index.
pub fn get_element_by_index(
  mb: ModuleBuilder,
  element_index: Int,
) -> Result(ElementDefinition, String) {
  list_index(mb.elements, list.length(mb.elements) - element_index - 1)
  |> result.replace_error(
    "Element index " <> int.to_string(element_index) <> " does not exist",
  )
}

/// Get a data definition by index.
pub fn get_data_by_index(
  mb: ModuleBuilder,
  data_index: Int,
) -> Result(DataDefinition, String) {
  list_index(mb.data, list.length(mb.data) - data_index - 1)
  |> result.replace_error(
    "Data index " <> int.to_string(data_index) <> " does not exist",
  )
}

/// Get a tag definition by index.
pub fn get_tag_by_index(
  mb: ModuleBuilder,
  tag_index: Int,
) -> Result(TagDefinition, String) {
  list_index(mb.tags, list.length(mb.tags) - tag_index - 1)
  |> result.replace_error(
    "Tag index " <> int.to_string(tag_index) <> " does not exist",
  )
}

/// Set the start function by index. It must take no arguments and produce no
/// results.
pub fn set_start_function(
  mb: ModuleBuilder,
  function_index: Int,
) -> Result(ModuleBuilder, String) {
  get_function_by_index(mb, function_index)
  |> result.try(fn(func) { get_type_by_index(mb, func.type_index) })
  |> result.try(fn(fn_type) {
    case fn_type {
      Func(params: [], result: [], ..) ->
        Ok(ModuleBuilder(..mb, start_function_index: Some(function_index)))
      _ -> Error("Start function must be [] -> []")
    }
  })
}

/// Add a memory with given limits (in units of page size).
pub fn add_memory(
  mb: ModuleBuilder,
  address_type: AddressType,
  limits: Limits,
) -> Result(ModuleBuilder, String) {
  add_memory_do(mb, MemoryDeclaration(address_type:, limits:))
}

/// Import a memory with given limits (in units of page size) from the given source.
pub fn import_memory(
  mb: ModuleBuilder,
  address_type: AddressType,
  limits: Limits,
  from: ImportSource,
) -> Result(ModuleBuilder, String) {
  add_memory_do(mb, MemoryImport(address_type:, limits:, from:))
}

fn add_memory_do(
  mb: ModuleBuilder,
  def: MemoryDefinition,
) -> Result(ModuleBuilder, String) {
  case mb.memories, def.limits.min, def.limits.max {
    _, n, _ | _, _, Some(n) if n > 65_536 ->
      Error("Memory limits may not exceed 2^16")
    _, _, _ ->
      Ok(
        ModuleBuilder(
          ..mb,
          memories: [def, ..mb.memories],
          next_memory_index: mb.next_memory_index + 1,
        ),
      )
  }
}

/// Create a builder for a passive element segment
pub fn create_passive_element_builder(
  mb: ModuleBuilder,
  ref_type: RefType,
) -> ElementBuilder {
  element_builder_for(mb, PassiveElement(ref_type, ElementByExpression([])))
}

/// Create a passive element segment from function indices.
/// To create an element containing other reference types, use `create_passive_element_builder`.
pub fn add_passive_element(
  mb: ModuleBuilder,
  ref_type: RefType,
  func_indices: List(Int),
) -> Result(ModuleBuilder, String) {
  use _ <- result.map(validate_function_indices(mb, func_indices, ref_type))
  let element =
    PassiveElement(
      ref_type: NonNull(HeapFunc),
      init: ElementByFunctionIndex(func_indices),
    )
  ModuleBuilder(..mb, elements: [element, ..mb.elements])
}

fn validate_function_indices(
  mb: ModuleBuilder,
  func_indices: List(Int),
  ref_type: RefType,
) -> Result(Nil, String) {
  list.try_each(func_indices, fn(fidx) {
    use f <- result.try(get_function_by_index(mb, fidx))
    match_ref_types(mb, NonNull(HeapType(f.type_index)), ref_type)
  })
}

/// Create a builder for a declarative element segment
pub fn create_declarative_element_builder(
  mb: ModuleBuilder,
  ref_type: RefType,
) -> ElementBuilder {
  element_builder_for(mb, DeclarativeElement(ref_type, ElementByExpression([])))
}

/// Create a declarative element segment from function indices.
/// To create an element containing other reference types, use `create_declarative_element_builder`.
pub fn add_declarative_element(
  mb: ModuleBuilder,
  ref_type: RefType,
  func_indices: List(Int),
) -> Result(ModuleBuilder, String) {
  use _ <- result.map(validate_function_indices(mb, func_indices, ref_type))
  let element =
    DeclarativeElement(
      ref_type: NonNull(HeapFunc),
      init: ElementByFunctionIndex(func_indices),
    )
  ModuleBuilder(..mb, elements: [element, ..mb.elements])
}

/// Create a builder for the offset expression of an active element segment.
/// Once the offset is finalized, a builder for the segment will be produced.
pub fn create_active_element_offset_builder_for_element_builder(
  mb: ModuleBuilder,
  ref_type: RefType,
  table_index: Int,
) -> Result(CodeBuilder, String) {
  use table <- result.try(get_table_by_index(mb, table_index))
  use _ <- result.try(match_ref_types(mb, ref_type, table.ref_type))
  create_code_builder(
    mb,
    BuildActiveElementOffsetExpr(ref_type, table_index),
    [],
    [],
    [address_to_value_type(table.address_type)],
  )
}

pub fn finalize_active_element_offset_for_element_builder(
  cb: CodeBuilder,
) -> Result(ElementBuilder, String) {
  case cb.builds, cb.label_stack {
    BuildActiveElementOffsetExpr(ref_type:, table_index:), [] -> {
      let offset = list.reverse(cb.code)
      Ok(element_builder_for(
        cb.module_builder,
        ActiveElement(
          ref_type:,
          init: ElementByExpression([]),
          table_index:,
          offset:,
        ),
      ))
    }
    BuildActiveElementOffsetExpr(..), _ -> Error("Initializer incomplete")
    _, _ ->
      Error(
        "CodeBuilder does not build a table offset for active element by expression",
      )
  }
}

/// Create a builder for the offset expression of an active element segment.
/// Once the offset is finalized, the element segment will be added to the `ModuleBuilder`.
pub fn create_active_element_offset_builder_by_indices(
  mb: ModuleBuilder,
  ref_type: RefType,
  table_index: Int,
  func_indices: List(Int),
) -> Result(CodeBuilder, String) {
  use _ <- result.try(validate_function_indices(mb, func_indices, ref_type))
  use table <- result.try(get_table_by_index(mb, table_index))
  use _ <- result.try(match_ref_types(mb, ref_type, table.ref_type))
  create_code_builder(
    mb,
    BuildActiveElementOffsetIdx(func_indices, table_index),
    [],
    [],
    [address_to_value_type(table.address_type)],
  )
}

pub fn finalize_active_element_offset_by_indices(
  mb: ModuleBuilder,
  cb: CodeBuilder,
) -> Result(ModuleBuilder, String) {
  case cb.builds, cb.label_stack {
    BuildActiveElementOffsetIdx(func_indices:, table_index:), [] -> {
      let offset = list.reverse(cb.code)
      let element =
        ActiveElement(
          ref_type: NonNull(HeapFunc),
          init: ElementByFunctionIndex(func_indices),
          table_index:,
          offset:,
        )
      Ok(ModuleBuilder(..mb, elements: [element, ..mb.elements]))
    }
    BuildActiveDataOffset(..), _ -> Error("Initializer incomplete")
    _, _ ->
      Error(
        "CodeBuilder does not build a table offset for active element by expression",
      )
  }
}

pub fn create_element_initializer_builder(
  eb: ElementBuilder,
) -> Result(CodeBuilder, String) {
  create_code_builder(eb.module_builder, BuildElementInitializer, [], [], [
    Ref(eb.builds.ref_type),
  ])
}

/// Finalize an element initializer, adding it to the element segment
pub fn finalize_element_initializer(
  eb: ElementBuilder,
  cb: CodeBuilder,
) -> Result(ElementBuilder, String) {
  case cb.builds, cb.label_stack {
    BuildElementInitializer, [] -> {
      use <- bool.guard(
        cb.result != [Ref(eb.builds.ref_type)],
        Error("CodeBuilder returns unexpected ref_type"),
      )
      let init = list.reverse(cb.code)
      let eb = ElementBuilder(..eb, inits: [init, ..eb.inits])
      Ok(eb)
    }
    BuildElementInitializer, _ -> Error("Initializer incomplete")
    _, _ -> Error("CodeBuilder does not build an element initializer")
  }
}

/// Finalize an elements segment, adding it to the ModuleBuilder
pub fn finalize_element(
  mb: ModuleBuilder,
  eb: ElementBuilder,
) -> Result(ModuleBuilder, String) {
  let init = ElementByExpression(list.reverse(eb.inits))
  let element = eb.builds
  use element <- result.map(case element {
    PassiveElement(..) -> Ok(PassiveElement(..element, init:))
    ActiveElement(..) -> Ok(ActiveElement(..element, init:))
    DeclarativeElement(..) -> Ok(DeclarativeElement(..element, init:))
  })
  ModuleBuilder(..mb, elements: [element, ..mb.elements])
}

fn element_builder_for(
  mb: ModuleBuilder,
  segment: ElementDefinition,
) -> ElementBuilder {
  ElementBuilder(module_builder: mb, builds: segment, inits: [])
}

/// Add a passive data segment.
pub fn add_passive_data(
  mb: ModuleBuilder,
  init: BitArray,
) -> Result(ModuleBuilder, String) {
  use _ <- result.map(ensure_data_is_bytes(init))
  ModuleBuilder(..mb, data: [PassiveData(init), ..mb.data])
}

/// Create a builder for an active data segment.
///
/// The builder is for code that sets the offset in memory where the data is to be written.
pub fn create_active_data_builder(
  mb: ModuleBuilder,
  init: BitArray,
  memory_index: Int,
) -> Result(CodeBuilder, String) {
  use _ <- result.try(ensure_data_is_bytes(init))
  use mem <- result.try(get_memory_by_index(mb, memory_index))
  create_code_builder(mb, BuildActiveDataOffset(init:, memory_index:), [], [], [
    address_to_value_type(mem.address_type),
  ])
}

/// Complete the `CodeBuilder` and add the data segment to the `ModuleBuilder`.
pub fn finalize_active_data(
  mb: ModuleBuilder,
  cb: CodeBuilder,
) -> Result(ModuleBuilder, String) {
  case cb.builds, cb.label_stack {
    BuildActiveDataOffset(init:, memory_index:), [] -> {
      let offset = list.reverse(cb.code)
      let data = ActiveData(init:, memory_index:, offset:)
      Ok(ModuleBuilder(..mb, data: [data, ..mb.data]))
    }
    BuildActiveDataOffset(..), _ -> Error("Initializer incomplete")
    _, _ -> Error("CodeBuilder does not build a memory offset for active data")
  }
}

fn ensure_data_is_bytes(init: BitArray) -> Result(Nil, String) {
  case bit_array.bit_size(init) % 8 {
    0 -> Ok(Nil)
    _ -> Error("Data must be a whole number of bytes")
  }
}

/// Add a tag to the `ModuleBuilder`.
pub fn add_tag(
  mb: ModuleBuilder,
  type_index: Int,
) -> Result(ModuleBuilder, String) {
  check_tag(mb, type_index)
  |> result.replace(
    ModuleBuilder(
      ..mb,
      tags: [Tag(type_index:), ..mb.tags],
      next_tag_index: mb.next_tag_index + 1,
    ),
  )
}

pub fn check_tag(mb: ModuleBuilder, type_index: Int) -> Result(Nil, String) {
  use t <- result.try(get_type_by_index(mb, type_index))
  case t {
    Func(result: [], ..) -> Ok(Nil)
    Func(result: _, ..) ->
      Error(
        "Type $"
        <> int.to_string(type_index)
        <> " is a func with non-empty result",
      )
    _ -> Error("Type $" <> int.to_string(type_index) <> " is not a func")
  }
}

// --------------------------------------------------------------------------- 
// WebAssembly binary encoding
// --------------------------------------------------------------------------- 

/// Convert the WebAssembly to binary and output to file.
///
/// Assumes the WebAssembly module is valid.
pub fn emit_module(
  mb: ModuleBuilder,
  os: OutputStream(s, e),
) -> Result(s, EmissionError(e)) {
  // TODO: validation

  let header = <<0x00, 0x61, 0x73, 0x6d>>
  let version = <<0x01, 0x00, 0x00, 0x00>>
  use os <- result.try(write_bytes(os, bt(<<header:bits, version:bits>>)))

  // emit types
  let types = list.reverse(mb.types) |> list.map(encode_type_group)
  use os <- result.try(emit_vector_section_conditional(os, section_type, types))

  // emit imports
  let func_imports =
    list.reverse(mb.functions)
    |> list.filter_map(fn(func) {
      case func {
        FunctionImport(type_index:, from:, ..) ->
          Ok(ImportFunction(from.module, from.name, type_index))
        _ -> Error(Nil)
      }
    })
  let table_imports =
    list.reverse(mb.tables)
    |> list.filter_map(fn(table) {
      case table {
        TableImport(address_type:, limits:, ref_type:, from:) ->
          Ok(ImportTable(
            from.module,
            from.name,
            address_type:,
            limits:,
            ref_type:,
          ))
        _ -> Error(Nil)
      }
    })
  let memory_imports =
    list.reverse(mb.memories)
    |> list.filter_map(fn(memory) {
      case memory {
        MemoryImport(address_type:, limits:, from:) ->
          Ok(ImportMemory(from.module, from.name, address_type:, limits:))
        _ -> Error(Nil)
      }
    })
  let global_imports =
    list.reverse(mb.globals)
    |> list.filter_map(fn(global) {
      case global {
        GlobalImport(mutable:, value_type:, from:, ..) ->
          Ok(ImportGlobal(from.module, from.name, mutable:, value_type:))
        _ -> Error(Nil)
      }
    })
  let tag_imports =
    list.reverse(mb.tags)
    |> list.filter_map(fn(tag) {
      case tag {
        TagImport(type_index:, from:) ->
          Ok(ImportTag(from.module, from.name, type_index))
        _ -> Error(Nil)
      }
    })
  let imports =
    list.flatten([
      func_imports,
      table_imports,
      memory_imports,
      global_imports,
      tag_imports,
    ])
    |> list.map(encode_import)
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_import,
    imports,
  ))

  // emit function type declarations
  let func_types =
    list.reverse(mb.functions)
    |> list.filter_map(fn(func) {
      case func {
        FunctionImplementation(type_index:, ..) ->
          Ok(bt(leb128_encode_unsigned(type_index)))
        FunctionImport(..) -> Error(Nil)
        FunctionMissing(..) -> Error(Nil)
      }
    })
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_func,
    func_types,
  ))

  // emit tables
  let tables =
    list.reverse(mb.tables)
    |> list.filter_map(fn(table) {
      let type_encoding =
        encode_table_type(table.address_type, table.limits, table.ref_type)
      case table {
        TableImport(..) -> Error(Nil)
        TableDefault(..) -> Ok(type_encoding)
        TableInitialization(offset:, ..) ->
          bytes_tree.concat([
            bt(<<0x40, 0x00>>),
            type_encoding,
            ..list.map(offset, encode_instruction)
          ])
          |> Ok
      }
    })
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_table,
    tables,
  ))

  // emit memory declarations
  let memories =
    list.reverse(mb.memories)
    |> list.filter_map(fn(memory) {
      case memory {
        MemoryDeclaration(address_type:, limits:) ->
          Ok(encode_limits(address_type, limits))
        _ -> Error(Nil)
      }
    })
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_memory,
    memories,
  ))

  // emit tags
  let tags =
    list.reverse(mb.tags)
    |> list.filter_map(fn(tag) {
      case tag {
        Tag(type_index:) -> Ok(encode_tag(type_index))
        _ -> Error(Nil)
      }
    })
  use os <- result.try(emit_vector_section_conditional(os, section_tag, tags))

  // emit globals
  let globals =
    list.reverse(mb.globals)
    |> list.filter_map(fn(global) {
      case global {
        GlobalInitialization(mutable:, value_type:, code:, ..) ->
          Ok(encode_global(mutable, value_type, code))
        _ -> Error(Nil)
      }
    })
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_global,
    globals,
  ))

  // emit exports
  let exports =
    list.reverse(mb.exports)
    |> list.map(encode_export)
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_export,
    exports,
  ))

  // emit start section
  use os <- result.try(case mb.start_function_index {
    Some(function_index) ->
      write_bytes(
        os,
        encode_section(
          section_start,
          bt(leb128_encode_unsigned(function_index)),
        ),
      )
    None -> Ok(os)
  })

  // emit element section
  let elements =
    list.reverse(mb.elements)
    |> list.map(encode_element)
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_elem,
    elements,
  ))

  // emit data count section
  use os <- result.try(case list.length(mb.data) {
    0 -> Ok(os)
    n ->
      write_bytes(
        os,
        encode_section(section_data_count, bt(leb128_encode_unsigned(n))),
      )
  })

  // emit function code
  let func_codes =
    list.reverse(mb.functions)
    |> list.filter_map(fn(func) {
      case func {
        FunctionImplementation(locals:, code:, ..) ->
          Ok(encode_function_code(locals, code))
        FunctionImport(..) -> Error(Nil)
        FunctionMissing(..) -> Error(Nil)
      }
    })
  use os <- result.try(emit_vector_section_conditional(
    os,
    section_code,
    func_codes,
  ))

  // emit data section
  use data <- result.try(
    list.reverse(mb.data)
    |> list.try_map(encode_data),
  )
  use os <- result.try(emit_vector_section_conditional(os, section_data, data))

  // emit names
  let names_data = encode_names(mb)
  use os <- result.map(case bytes_tree.byte_size(names_data) > 0 {
    True -> write_bytes(os, encode_custom_section("name", encode_names(mb)))
    False -> Ok(os)
  })

  os.stream
}

fn emit_vector_section_conditional(
  os: OutputStream(s, e),
  section_id: BitArray,
  vector: List(BytesTree),
) -> Result(OutputStream(s, e), EmissionError(e)) {
  case vector == [] {
    False -> write_bytes(os, encode_section(section_id, encode_vector(vector)))
    True -> Ok(os)
  }
}

fn write_bytes(
  os: OutputStream(s, e),
  bytes: BytesTree,
) -> Result(OutputStream(s, e), EmissionError(e)) {
  os.write_bytes(os.stream, bytes_tree.to_bit_array(bytes))
  |> result.map_error(OutputStreamError)
  |> result.map(fn(stream) { OutputStream(..os, stream:) })
}

fn encode_section(section_id: BitArray, data: BytesTree) -> BytesTree {
  bytes_tree.prepend(to: prepend_byte_size(data), prefix: section_id)
}

fn encode_custom_section(name: String, data: BytesTree) -> BytesTree {
  encode_section(
    section_custom,
    bytes_tree.prepend_tree(prefix: encode_name(name), to: data),
  )
}

fn prepend_byte_size(data: BytesTree) -> BytesTree {
  bytes_tree.prepend(
    to: data,
    prefix: leb128_encode_unsigned(bytes_tree.byte_size(data)),
  )
}

fn encode_vector(data: List(BytesTree)) -> BytesTree {
  bytes_tree.prepend(
    to: bytes_tree.concat(data),
    prefix: leb128_encode_unsigned(list.length(data)),
  )
}

fn leb128_encode_unsigned(u: Int) -> BitArray {
  case gleb128.encode_unsigned(u) {
    Ok(val) -> val
    Error(_) ->
      panic as {
        "Unable to encode " <> int.to_string(u) <> " as unsigned leb128"
      }
  }
}

fn encode_value_type(t: ValueType) -> BytesTree {
  case t {
    I32 -> bt(code_type_i32)
    I64 -> bt(code_type_i64)
    F32 -> bt(code_type_f32)
    F64 -> bt(code_type_f64)
    V128 -> bt(code_type_v128)
    Ref(ref_type) -> encode_ref_type(ref_type)
  }
}

fn encode_ref_type(t: RefType) -> BytesTree {
  case t {
    NonNull(heap_type:) ->
      bytes_tree.prepend(
        prefix: code_ref_non_null,
        to: encode_heap_type(heap_type),
      )
    Nullable(heap_type:) ->
      bytes_tree.prepend(
        prefix: code_ref_nullable,
        to: encode_heap_type(heap_type),
      )
  }
}

fn encode_heap_type(h: HeapType) -> BytesTree {
  case h {
    HeapAny -> code_type_abs_any
    HeapArray -> code_type_abs_array
    HeapEq -> code_type_abs_eq
    HeapExtern -> code_type_abs_extern
    HeapFunc -> code_type_abs_func
    HeapI31 -> code_type_abs_i31
    HeapNoExtern -> code_type_abs_noextern
    HeapNoFunc -> code_type_abs_nofunc
    HeapNone -> code_type_abs_none
    HeapStruct -> code_type_abs_struct
    HeapExn -> code_type_abs_exn
    HeapNoExn -> code_type_abs_noexn
    HeapType(index) -> leb128_encode_unsigned(index)
  }
  |> bt
}

fn encode_field_types(fs: List(FieldType)) -> BytesTree {
  list.map(fs, encode_field_type)
  |> encode_vector
}

fn encode_field_type(f: FieldType) -> BytesTree {
  let valtype = case f {
    PackedType(packed_type: I8, ..) -> bt(code_type_i8)
    PackedType(packed_type: I16, ..) -> bt(code_type_i16)
    ValueType(value_type:, ..) -> encode_value_type(value_type)
  }
  bytes_tree.append(to: valtype, suffix: encode_mutability(f.mutable))
}

fn encode_mutability(mutable: Mutability) -> BitArray {
  case mutable {
    Mutable -> code_var
    Immutable -> code_const
  }
}

fn encode_result_type(rs: List(ValueType)) -> BytesTree {
  list.map(rs, encode_value_type)
  |> encode_vector
}

fn encode_type_group(ts: List(SubType)) -> BytesTree {
  case ts {
    [SubFinal([], t)] -> encode_typedef(t)
    _ ->
      bytes_tree.prepend(
        prefix: code_type_rec,
        to: encode_vector(list.map(ts, encode_subtype)),
      )
  }
}

fn encode_subtype(t: SubType) -> BytesTree {
  let enc_def = encode_typedef(t.definition)
  let enc_sup =
    t.super_types
    |> list.map(leb128_encode_unsigned)
    |> list.map(bt)
    |> encode_vector
  case t {
    SubFinal(super_types: [], ..) -> [enc_def]
    SubOpen(..) -> [bt(code_type_sub_open), enc_sup, enc_def]
    SubFinal(..) -> [bt(code_type_sub_final), enc_sup, enc_def]
  }
  |> bytes_tree.concat
}

fn encode_typedef(t: CompositeType) -> BytesTree {
  case t {
    Array(item_type:, ..) -> [bt(code_type_array), encode_field_type(item_type)]
    Func(params:, result:, ..) -> [
      bt(code_type_func),
      encode_result_type(params),
      encode_result_type(result),
    ]
    Struct(field_types:, ..) -> [
      bt(code_type_struct),
      encode_field_types(field_types),
    ]
  }
  |> bytes_tree.concat
}

fn encode_import(i: Import) -> BytesTree {
  [
    encode_name(i.module),
    encode_name(i.name),
    case i {
      ImportFunction(type_index:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_function,
          to: bt(leb128_encode_unsigned(type_index)),
        )
      ImportTable(address_type:, limits:, ref_type:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_table,
          to: encode_table_type(address_type, limits, ref_type),
        )
      ImportMemory(address_type:, limits:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_memory,
          to: encode_limits(address_type, limits),
        )
      ImportGlobal(mutable:, value_type:, ..) ->
        bytes_tree.append(
          to: encode_value_type(value_type),
          suffix: encode_mutability(mutable),
        )
        |> bytes_tree.prepend(prefix: code_transport_global)
      ImportTag(type_index:, ..) ->
        bytes_tree.concat([
          bt(code_transport_tag),
          bt(<<0x00>>),
          bt(leb128_encode_unsigned(type_index)),
        ])
    },
  ]
  |> bytes_tree.concat
}

fn encode_table_type(
  address_type: AddressType,
  limits: Limits,
  ref_type: RefType,
) -> BytesTree {
  bytes_tree.concat([
    encode_ref_type(ref_type),
    encode_limits(address_type, limits),
  ])
}

fn encode_tag(type_index: Int) -> BytesTree {
  bt(<<0x00>>) |> bytes_tree.append(leb128_encode_unsigned(type_index))
}

fn encode_global(
  mutable: Mutability,
  value_type: ValueType,
  code: List(Instruction),
) -> BytesTree {
  [
    encode_value_type(value_type),
    bt(encode_mutability(mutable)),
    ..list.map(code, encode_instruction)
  ]
  |> bytes_tree.concat
}

fn encode_limits(address_type: AddressType, limits: Limits) -> BytesTree {
  case limits.max {
    None -> [
      case address_type {
        Address32 -> <<0x00>>
        Address64 -> <<0x04>>
      },
      leb128_encode_unsigned(limits.min),
    ]
    Some(max) -> [
      case address_type {
        Address32 -> <<0x01>>
        Address64 -> <<0x05>>
      },
      leb128_encode_unsigned(limits.min),
      leb128_encode_unsigned(max),
    ]
  }
  |> bytes_tree.concat_bit_arrays
}

fn encode_element(def: ElementDefinition) -> BytesTree {
  case def.init {
    ElementByFunctionIndex(func_indices) -> {
      let inits =
        list.map(func_indices, leb128_encode_unsigned)
        |> list.map(bt)
        |> encode_vector
      let header = case def {
        PassiveElement(..) -> bt(<<1, 0>>)
        ActiveElement(table_index: 0, offset:, ..) -> {
          bytes_tree.concat([
            bt(<<0>>),
            encode_expr(offset),
          ])
        }
        ActiveElement(table_index:, offset:, ..) -> {
          bytes_tree.concat([
            bt(<<2>>),
            bt(leb128_encode_unsigned(table_index)),
            encode_expr(offset),
            bt(<<0>>),
          ])
        }
        DeclarativeElement(..) -> bt(<<3, 0>>)
      }
      bytes_tree.append_tree(header, inits)
    }
    ElementByExpression(exprs) -> {
      let ref_type = encode_ref_type(def.ref_type)
      let inits = list.map(exprs, encode_expr) |> encode_vector
      let header = case def {
        PassiveElement(..) -> bt(<<5>>)
        ActiveElement(table_index:, offset:, ..) -> {
          bytes_tree.concat([
            bt(<<6>>),
            bt(leb128_encode_unsigned(table_index)),
            encode_expr(offset),
          ])
        }
        DeclarativeElement(..) -> bt(<<7>>)
      }
      bytes_tree.concat([header, ref_type, inits])
    }
  }
}

fn encode_expr(expr: List(Instruction)) -> BytesTree {
  list.map(expr, encode_instruction) |> bytes_tree.concat
}

fn encode_data(
  data_definition: DataDefinition,
) -> Result(BytesTree, EmissionError(e)) {
  case data_definition {
    PassiveData(init:) ->
      [<<0x01>>, leb128_encode_unsigned(bit_array.byte_size(init)), init]
      |> bytes_tree.concat_bit_arrays
      |> Ok
    ActiveData(init:, memory_index:, offset:) -> {
      let header = case memory_index {
        0 -> <<0x00>>
        n -> <<0x02, leb128_encode_unsigned(n):bits>>
      }
      [bt(header), encode_expr(offset)]
      |> list.append([
        bt(leb128_encode_unsigned(bit_array.byte_size(init))),
        bt(init),
      ])
      |> bytes_tree.concat
      |> Ok
    }
  }
}

fn encode_export(e: Export) -> BytesTree {
  [
    encode_name(e.name),
    case e {
      ExportFunction(function_index:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_function,
          to: bt(leb128_encode_unsigned(function_index)),
        )
      ExportGlobal(global_index:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_global,
          to: bt(leb128_encode_unsigned(global_index)),
        )
      ExportTable(table_index:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_table,
          to: bt(leb128_encode_unsigned(table_index)),
        )
      ExportMemory(memory_index:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_memory,
          to: bt(leb128_encode_unsigned(memory_index)),
        )
      ExportTag(tag_index:, ..) ->
        bytes_tree.prepend(
          prefix: code_transport_tag,
          to: bt(leb128_encode_unsigned(tag_index)),
        )
    },
  ]
  |> bytes_tree.concat
}

fn encode_name(name: String) -> BytesTree {
  prepend_byte_size(bytes_tree.from_string(name))
}

fn encode_function_code(
  locals: List(ValueType),
  code: List(Instruction),
) -> BytesTree {
  [encode_locals(locals), ..list.map(code, encode_instruction)]
  |> bytes_tree.concat
  |> prepend_byte_size
}

fn encode_locals(locals: List(ValueType)) -> BytesTree {
  rle(locals)
  |> list.map(fn(local) {
    let #(type_, count) = local
    bytes_tree.prepend(
      to: encode_value_type(type_),
      prefix: leb128_encode_unsigned(count),
    )
  })
  |> encode_vector
}

fn rle(l: List(a)) -> List(#(a, Int)) {
  list.fold(l, [], fn(acc, item) {
    case acc {
      [#(prev, count), ..rest] if prev == item -> [#(item, count + 1), ..rest]
      rest -> [#(item, 1), ..rest]
    }
  })
  |> list.reverse
}

fn encode_instruction(instr: Instruction) -> BytesTree {
  case instr {
    // Control instructions
    Unreachable -> bt(code_instr_unreachable)
    Nop -> bt(code_instr_nop)
    Block(block_type) ->
      bytes_tree.prepend(
        prefix: code_instr_block,
        to: encode_block_type(block_type),
      )
    Loop(block_type) ->
      bytes_tree.prepend(
        prefix: code_instr_loop,
        to: encode_block_type(block_type),
      )
    If(block_type) ->
      bytes_tree.prepend(
        prefix: code_instr_if,
        to: encode_block_type(block_type),
      )
    Else -> bt(code_instr_else)
    Branch(label_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_branch,
        leb128_encode_unsigned(label_index),
      ])
    BranchIf(label_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_branch_if,
        leb128_encode_unsigned(label_index),
      ])
    BranchTable(label_indices:, default_label_index:) ->
      bytes_tree.concat([
        bt(code_instr_branch_table),
        encode_vector(
          list.map(label_indices, fn(i) { bt(leb128_encode_unsigned(i)) }),
        ),
        bt(leb128_encode_unsigned(default_label_index)),
      ])
    Return -> bt(code_instr_return)
    Call(function_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_call,
        leb128_encode_unsigned(function_index),
      ])
    CallIndirect(table_index:, type_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_call_indirect,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(table_index),
      ])
    ReturnCall(function_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_return_call,
        leb128_encode_unsigned(function_index),
      ])
    ReturnCallIndirect(table_index:, type_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_return_call_indirect,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(table_index),
      ])
    CallRef(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_call_ref,
        leb128_encode_unsigned(type_index),
      ])
    ReturnCallRef(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_return_call_ref,
        leb128_encode_unsigned(type_index),
      ])
    BranchOnNull(label_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_branch_on_null,
        leb128_encode_unsigned(label_index),
      ])
    BranchOnNonNull(label_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_branch_on_non_null,
        leb128_encode_unsigned(label_index),
      ])
    BranchOnCast(label_index:, from_ref_type:, to_ref_type:) ->
      bytes_tree.concat([
        bt(code_instr_branch_on_cast),
        bt(encode_castop(from_ref_type, to_ref_type)),
        bt(leb128_encode_unsigned(label_index)),
        encode_heap_type(from_ref_type.heap_type),
        encode_heap_type(to_ref_type.heap_type),
      ])
    BranchOnCastFail(label_index:, from_ref_type:, to_ref_type:) ->
      bytes_tree.concat([
        bt(code_instr_branch_on_cast_fail),
        bt(encode_castop(from_ref_type, to_ref_type)),
        bt(leb128_encode_unsigned(label_index)),
        encode_heap_type(from_ref_type.heap_type),
        encode_heap_type(to_ref_type.heap_type),
      ])
    Throw(tag_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_throw,
        leb128_encode_unsigned(tag_index),
      ])
    ThrowRef -> bt(code_instr_throw_ref)
    TryTable(block_type:, catch:) ->
      bytes_tree.concat([
        bt(code_instr_try_table),
        encode_block_type(block_type),
        encode_vector(list.map(catch, encode_catch)),
      ])
    End -> bt(code_instr_end)
    //
    // Reference instructions
    RefNull(heap_type) ->
      bytes_tree.prepend(
        prefix: code_instr_ref_null,
        to: encode_heap_type(heap_type),
      )
    RefFunc(function_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_ref_func,
        leb128_encode_unsigned(function_index),
      ])
    RefIsNull -> bt(code_instr_ref_is_null)
    RefAsNonNull -> bt(code_instr_ref_as_non_null)
    RefEq -> bt(code_instr_ref_eq)
    RefTest(NonNull(heap_type)) ->
      bytes_tree.prepend(
        prefix: code_instr_ref_test_nonnull,
        to: encode_heap_type(heap_type),
      )
    RefTest(Nullable(heap_type)) ->
      bytes_tree.prepend(
        prefix: code_instr_ref_test_nullable,
        to: encode_heap_type(heap_type),
      )
    RefCast(NonNull(heap_type)) ->
      bytes_tree.prepend(
        prefix: code_instr_ref_cast_nonnull,
        to: encode_heap_type(heap_type),
      )
    RefCast(Nullable(heap_type)) ->
      bytes_tree.prepend(
        prefix: code_instr_ref_cast_nullable,
        to: encode_heap_type(heap_type),
      )
    StructNew(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_struct_new,
        leb128_encode_unsigned(type_index),
      ])
    StructNewDefault(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_struct_new_default,
        leb128_encode_unsigned(type_index),
      ])
    StructGet(type_index, field_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_struct_get,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(field_index),
      ])
    StructGetS(type_index, field_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_struct_get_s,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(field_index),
      ])
    StructGetU(type_index, field_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_struct_get_u,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(field_index),
      ])
    StructSet(type_index, field_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_struct_set,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(field_index),
      ])
    ArrayNew(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_new,
        leb128_encode_unsigned(type_index),
      ])
    ArrayNewDefault(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_new_default,
        leb128_encode_unsigned(type_index),
      ])
    ArrayNewFixed(type_index:, size:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_new_fixed,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(size),
      ])
    ArrayNewElem(type_index:, element_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_new_elem,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(element_index),
      ])
    ArrayNewData(type_index:, data_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_new_data,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(data_index),
      ])
    ArrayGet(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_get,
        leb128_encode_unsigned(type_index),
      ])
    ArrayGetS(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_get_s,
        leb128_encode_unsigned(type_index),
      ])
    ArrayGetU(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_get_u,
        leb128_encode_unsigned(type_index),
      ])
    ArraySet(type_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_set,
        leb128_encode_unsigned(type_index),
      ])
    ArrayLen -> bytes_tree.concat_bit_arrays([code_instr_array_len])
    ArrayFill(type_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_fill,
        leb128_encode_unsigned(type_index),
      ])
    ArrayCopy(type_index:, source_type_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_copy,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(source_type_index),
      ])
    ArrayInitElem(type_index:, element_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_init_elem,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(element_index),
      ])
    ArrayInitData(type_index:, data_index:) ->
      bytes_tree.concat_bit_arrays([
        code_instr_array_init_data,
        leb128_encode_unsigned(type_index),
        leb128_encode_unsigned(data_index),
      ])
    RefI31 -> code_instr_ref_i31 |> bt
    I31GetS -> code_instr_i31_get_s |> bt
    I31GetU -> code_instr_i31_get_u |> bt
    AnyConvertExtern -> code_instr_any_convert_extern |> bt
    ExternConvertAny -> code_instr_extern_convert_any |> bt
    //
    // Parametric instructions
    Drop -> bt(code_instr_drop)
    Select([]) -> bt(code_instr_select)
    Select(types) ->
      bytes_tree.prepend(
        prefix: code_instr_select_typed,
        to: list.map(types, encode_value_type) |> encode_vector,
      )
    //
    // Variable instructions
    LocalGet(local_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_local_get,
        leb128_encode_unsigned(local_index),
      ])
    LocalSet(local_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_local_set,
        leb128_encode_unsigned(local_index),
      ])
    LocalTee(local_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_local_tee,
        leb128_encode_unsigned(local_index),
      ])
    GlobalGet(global_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_global_get,
        leb128_encode_unsigned(global_index),
      ])
    GlobalSet(global_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_global_set,
        leb128_encode_unsigned(global_index),
      ])
    //
    // Table instructions
    TableGet(table_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_get,
        leb128_encode_unsigned(table_index),
      ])
    }
    TableSet(table_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_set,
        leb128_encode_unsigned(table_index),
      ])
    }
    TableSize(table_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_size,
        leb128_encode_unsigned(table_index),
      ])
    }
    TableGrow(table_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_grow,
        leb128_encode_unsigned(table_index),
      ])
    }
    TableFill(table_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_fill,
        leb128_encode_unsigned(table_index),
      ])
    }
    TableCopy(table_index, source_table_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_copy,
        leb128_encode_unsigned(table_index),
        leb128_encode_unsigned(source_table_index),
      ])
    }
    TableInit(table_index, element_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_table_init,
        leb128_encode_unsigned(element_index),
        leb128_encode_unsigned(table_index),
      ])
    }
    ElemDrop(element_index) -> {
      bytes_tree.concat_bit_arrays([
        code_instr_elem_drop,
        leb128_encode_unsigned(element_index),
      ])
    }
    //
    // Memory instructions
    I32Load(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_load, memory_index, offset, align)
    I64Load(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load, memory_index, offset, align)
    F32Load(memory_index, offset, align) ->
      emit_load_store(code_instr_f32_load, memory_index, offset, align)
    F64Load(memory_index, offset, align) ->
      emit_load_store(code_instr_f64_load, memory_index, offset, align)
    I32Load8S(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_load8_s, memory_index, offset, align)
    I32Load8U(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_load8_u, memory_index, offset, align)
    I32Load16S(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_load16_s, memory_index, offset, align)
    I32Load16U(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_load16_u, memory_index, offset, align)
    I64Load8S(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load8_s, memory_index, offset, align)
    I64Load8U(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load8_u, memory_index, offset, align)
    I64Load16S(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load16_s, memory_index, offset, align)
    I64Load16U(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load16_u, memory_index, offset, align)
    I64Load32S(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load32_s, memory_index, offset, align)
    I64Load32U(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_load32_u, memory_index, offset, align)
    I32Store(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_store, memory_index, offset, align)
    I64Store(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_store, memory_index, offset, align)
    F32Store(memory_index, offset, align) ->
      emit_load_store(code_instr_f32_store, memory_index, offset, align)
    F64Store(memory_index, offset, align) ->
      emit_load_store(code_instr_f64_store, memory_index, offset, align)
    I32Store8(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_store8, memory_index, offset, align)
    I32Store16(memory_index, offset, align) ->
      emit_load_store(code_instr_i32_store16, memory_index, offset, align)
    I64Store8(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_store8, memory_index, offset, align)
    I64Store16(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_store16, memory_index, offset, align)
    I64Store32(memory_index, offset, align) ->
      emit_load_store(code_instr_i64_store32, memory_index, offset, align)
    MemorySize(memory_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_memory_size,
        leb128_encode_unsigned(memory_index),
      ])
    MemoryGrow(memory_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_memory_grow,
        leb128_encode_unsigned(memory_index),
      ])
    MemoryFill(memory_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_memory_fill,
        leb128_encode_unsigned(memory_index),
      ])
    MemoryCopy(memory_index, source_memory_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_memory_copy,
        leb128_encode_unsigned(memory_index),
        leb128_encode_unsigned(source_memory_index),
      ])
    MemoryInit(memory_index, data_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_memory_init,
        leb128_encode_unsigned(data_index),
        leb128_encode_unsigned(memory_index),
      ])
    DataDrop(data_index) ->
      bytes_tree.concat_bit_arrays([
        code_instr_data_drop,
        leb128_encode_unsigned(data_index),
      ])
    //
    // Numeric instructions
    I32Const(value) ->
      bytes_tree.concat_bit_arrays([
        code_instr_i32_const,
        gleb128.encode_signed(case value.int > int32_s_max {
          False -> value.int
          // reinterpret the unsigned value as signed
          True -> value.int - int32_u_max - 1
        }),
      ])
    I64Const(value) ->
      bytes_tree.concat_bit_arrays([
        code_instr_i64_const,
        gleb128.encode_signed(case value.int > int64_s_max {
          False -> value.int
          // reinterpret the unsigned value as signed
          True -> value.int - int64_u_max - 1
        }),
      ])
    F32Const(value) ->
      bytes_tree.concat_bit_arrays([
        code_instr_f32_const,
        case value {
          Finite(value:) ->
            ieee_float.finite(value)
            |> ieee_float.to_bytes_32_le
          Infinity(sign: Positive) ->
            ieee_float.negative_infinity() |> ieee_float.to_bytes_32_le
          Infinity(Negative) ->
            ieee_float.negative_infinity() |> ieee_float.to_bytes_32_le
          NaN(sign:, payload:) -> <<
            case sign {
              Positive -> 0
              Negative -> 1
            }:size(1),
            0xFF:size(8),
            payload:size(23),
          >>
        },
      ])
    F64Const(value) ->
      bytes_tree.concat_bit_arrays([
        code_instr_f64_const,
        case value {
          Finite(value:) ->
            ieee_float.finite(value)
            |> ieee_float.to_bytes_64_le
          Infinity(sign: Positive) ->
            ieee_float.negative_infinity() |> ieee_float.to_bytes_64_le
          Infinity(Negative) ->
            ieee_float.negative_infinity() |> ieee_float.to_bytes_64_le
          NaN(sign:, payload:) -> <<
            case sign {
              Positive -> 0
              Negative -> 1
            }:size(1),
            0x7FF:size(11),
            payload:size(52),
          >>
        },
      ])
    I32EqZ -> bt(code_instr_i32_eq_z)
    I32Eq -> bt(code_instr_i32_eq)
    I32NE -> bt(code_instr_i32_ne)
    I32LtS -> bt(code_instr_i32_lt_s)
    I32LtU -> bt(code_instr_i32_lt_u)
    I32GtS -> bt(code_instr_i32_gt_s)
    I32GtU -> bt(code_instr_i32_gt_u)
    I32LeS -> bt(code_instr_i32_le_s)
    I32LeU -> bt(code_instr_i32_le_u)
    I32GeS -> bt(code_instr_i32_ge_s)
    I32GeU -> bt(code_instr_i32_ge_u)
    I64EqZ -> bt(code_instr_i64_eq_z)
    I64Eq -> bt(code_instr_i64_eq)
    I64NE -> bt(code_instr_i64_ne)
    I64LtS -> bt(code_instr_i64_lt_s)
    I64LtU -> bt(code_instr_i64_lt_u)
    I64GtS -> bt(code_instr_i64_gt_s)
    I64GtU -> bt(code_instr_i64_gt_u)
    I64LeS -> bt(code_instr_i64_le_s)
    I64LeU -> bt(code_instr_i64_le_u)
    I64GeS -> bt(code_instr_i64_ge_s)
    I64GeU -> bt(code_instr_i64_ge_u)
    F32Eq -> bt(code_instr_f32_eq)
    F32NE -> bt(code_instr_f32_ne)
    F32Lt -> bt(code_instr_f32_lt)
    F32Gt -> bt(code_instr_f32_gt)
    F32Le -> bt(code_instr_f32_le)
    F32Ge -> bt(code_instr_f32_ge)
    F64Eq -> bt(code_instr_f64_eq)
    F64NE -> bt(code_instr_f64_ne)
    F64Lt -> bt(code_instr_f64_lt)
    F64Gt -> bt(code_instr_f64_gt)
    F64Le -> bt(code_instr_f64_le)
    F64Ge -> bt(code_instr_f64_ge)
    I32CntLZ -> bt(code_instr_i32_cnt_lz)
    I32CntTZ -> bt(code_instr_i32_cnt_tz)
    I32PopCnt -> bt(code_instr_i32_pop_cnt)
    I32Extend8S -> bt(code_instr_i32_extend8_s)
    I32Extend16S -> bt(code_instr_i32_extend16_s)
    I32Add -> bt(code_instr_i32_add)
    I32Sub -> bt(code_instr_i32_sub)
    I32Mul -> bt(code_instr_i32_mul)
    I32DivS -> bt(code_instr_i32_div_s)
    I32DivU -> bt(code_instr_i32_div_u)
    I32RemS -> bt(code_instr_i32_rem_s)
    I32RemU -> bt(code_instr_i32_rem_u)
    I32And -> bt(code_instr_i32_and)
    I32Or -> bt(code_instr_i32_or)
    I32Xor -> bt(code_instr_i32_xor)
    I32ShL -> bt(code_instr_i32_sh_l)
    I32ShRS -> bt(code_instr_i32_sh_r_s)
    I32ShRU -> bt(code_instr_i32_sh_r_u)
    I32RotL -> bt(code_instr_i32_rot_l)
    I32RotR -> bt(code_instr_i32_rot_r)
    I64CntLZ -> bt(code_instr_i64_cnt_lz)
    I64CntTZ -> bt(code_instr_i64_cnt_tz)
    I64PopCnt -> bt(code_instr_i64_pop_cnt)
    I64Extend8S -> bt(code_instr_i64_extend8_s)
    I64Extend16S -> bt(code_instr_i64_extend16_s)
    I64Extend32S -> bt(code_instr_i64_extend32_s)
    I64Add -> bt(code_instr_i64_add)
    I64Sub -> bt(code_instr_i64_sub)
    I64Mul -> bt(code_instr_i64_mul)
    I64DivS -> bt(code_instr_i64_div_s)
    I64DivU -> bt(code_instr_i64_div_u)
    I64RemS -> bt(code_instr_i64_rem_s)
    I64RemU -> bt(code_instr_i64_rem_u)
    I64And -> bt(code_instr_i64_and)
    I64Or -> bt(code_instr_i64_or)
    I64Xor -> bt(code_instr_i64_xor)
    I64ShL -> bt(code_instr_i64_sh_l)
    I64ShRS -> bt(code_instr_i64_sh_r_s)
    I64ShRU -> bt(code_instr_i64_sh_r_u)
    I64RotL -> bt(code_instr_i64_rot_l)
    I64RotR -> bt(code_instr_i64_rot_r)
    F32Abs -> bt(code_instr_f32_abs)
    F32Neg -> bt(code_instr_f32_neg)
    F32Ceil -> bt(code_instr_f32_ceil)
    F32Floor -> bt(code_instr_f32_floor)
    F32Trunc -> bt(code_instr_f32_trunc)
    F32Nearest -> bt(code_instr_f32_nearest)
    F32Sqrt -> bt(code_instr_f32_sqrt)
    F32Add -> bt(code_instr_f32_add)
    F32Sub -> bt(code_instr_f32_sub)
    F32Mul -> bt(code_instr_f32_mul)
    F32Div -> bt(code_instr_f32_div)
    F32Min -> bt(code_instr_f32_min)
    F32Max -> bt(code_instr_f32_max)
    F32CopySign -> bt(code_instr_f32_copy_sign)
    F64Abs -> bt(code_instr_f64_abs)
    F64Neg -> bt(code_instr_f64_neg)
    F64Ceil -> bt(code_instr_f64_ceil)
    F64Floor -> bt(code_instr_f64_floor)
    F64Trunc -> bt(code_instr_f64_trunc)
    F64Nearest -> bt(code_instr_f64_nearest)
    F64Sqrt -> bt(code_instr_f64_sqrt)
    F64Add -> bt(code_instr_f64_add)
    F64Sub -> bt(code_instr_f64_sub)
    F64Mul -> bt(code_instr_f64_mul)
    F64Div -> bt(code_instr_f64_div)
    F64Min -> bt(code_instr_f64_min)
    F64Max -> bt(code_instr_f64_max)
    F64CopySign -> bt(code_instr_f64_copy_sign)
    I32WrapI64 -> bt(code_instr_i32_wrap_i64)
    I32TruncF32S -> bt(code_instr_i32_trunc_f32_s)
    I32TruncF32U -> bt(code_instr_i32_trunc_f32_u)
    I32TruncF64S -> bt(code_instr_i32_trunc_f64_s)
    I32TruncF64U -> bt(code_instr_i32_trunc_f64_u)
    I32TruncSatF32S -> bt(code_instr_i32_trunc_sat_f32_s)
    I32TruncSatF32U -> bt(code_instr_i32_trunc_sat_f32_u)
    I32TruncSatF64S -> bt(code_instr_i32_trunc_sat_f64_s)
    I32TruncSatF64U -> bt(code_instr_i32_trunc_sat_f64_u)
    I64ExtendI32S -> bt(code_instr_i64_extend_i32_s)
    I64ExtendI32U -> bt(code_instr_i64_extend_i32_u)
    I64TruncF32S -> bt(code_instr_i64_trunc_f32_s)
    I64TruncF32U -> bt(code_instr_i64_trunc_f32_u)
    I64TruncF64S -> bt(code_instr_i64_trunc_f64_s)
    I64TruncF64U -> bt(code_instr_i64_trunc_f64_u)
    I64TruncSatF32S -> bt(code_instr_i64_trunc_sat_f32_s)
    I64TruncSatF32U -> bt(code_instr_i64_trunc_sat_f32_u)
    I64TruncSatF64S -> bt(code_instr_i64_trunc_sat_f64_s)
    I64TruncSatF64U -> bt(code_instr_i64_trunc_sat_f64_u)
    F32DemoteF64 -> bt(code_instr_f32_demote_f64)
    F32ConvertI32S -> bt(code_instr_f32_convert_i32_s)
    F32ConvertI32U -> bt(code_instr_f32_convert_i32_u)
    F32ConvertI64S -> bt(code_instr_f32_convert_i64_s)
    F32ConvertI64U -> bt(code_instr_f32_convert_i64_u)
    F64PromoteF32 -> bt(code_instr_f64_promote_f32)
    F64ConvertI32S -> bt(code_instr_f64_convert_i32_s)
    F64ConvertI32U -> bt(code_instr_f64_convert_i32_u)
    F64ConvertI64S -> bt(code_instr_f64_convert_i64_s)
    F64ConvertI64U -> bt(code_instr_f64_convert_i64_u)
    I32ReinterpretF32 -> bt(code_instr_i32_reinterpret_f32)
    I64ReinterpretF64 -> bt(code_instr_i64_reinterpret_f64)
    F32ReinterpretI32 -> bt(code_instr_f32_reinterpret_i32)
    F64ReinterpretI64 -> bt(code_instr_f64_reinterpret_i64)
    //
    // Vector instructions
    // TODO: vector instructions
  }
}

fn encode_castop(from_ref_type: RefType, to_ref_type: RefType) -> BitArray {
  let a = case from_ref_type {
    NonNull(..) -> 0
    Nullable(..) -> 1
  }
  let b = case to_ref_type {
    NonNull(..) -> 0
    Nullable(..) -> 2
  }
  <<{ a + b }>>
}

fn encode_catch(catch: Catch) -> BytesTree {
  case catch {
    Catch(tag_index:, label_index:) ->
      bytes_tree.concat_bit_arrays([
        <<0x00>>,
        leb128_encode_unsigned(tag_index),
        leb128_encode_unsigned(label_index),
      ])
    CatchRef(tag_index:, label_index:) ->
      bytes_tree.concat_bit_arrays([
        <<0x01>>,
        leb128_encode_unsigned(tag_index),
        leb128_encode_unsigned(label_index),
      ])
    CatchAll(label_index:) ->
      bytes_tree.concat_bit_arrays([
        <<0x02>>,
        leb128_encode_unsigned(label_index),
      ])
    CatchAllRef(label_index:) ->
      bytes_tree.concat_bit_arrays([
        <<0x03>>,
        leb128_encode_unsigned(label_index),
      ])
  }
}

fn emit_load_store(
  instr: BitArray,
  memory_index: Int,
  offset: Int,
  align: Int,
) -> BytesTree {
  case memory_index == 0 {
    True ->
      bytes_tree.concat_bit_arrays([
        instr,
        leb128_encode_unsigned(align),
        leb128_encode_unsigned(offset),
      ])
    False ->
      bytes_tree.concat_bit_arrays([
        instr,
        leb128_encode_unsigned(align + 64),
        leb128_encode_unsigned(memory_index),
        leb128_encode_unsigned(offset),
      ])
  }
}

fn encode_block_type(t: BlockType) -> BytesTree {
  case t {
    BlockEmpty -> bt(code_type_empty)
    BlockValue(vt) -> encode_value_type(vt)
    BlockTypeUse(idx) -> bt(gleb128.encode_signed(idx))
  }
}

fn encode_names(mb: ModuleBuilder) -> BytesTree {
  let module_name =
    case mb.name {
      None -> bytes_tree.new()
      Some(name) -> encode_name(name)
    }
    |> encode_name_subsection(names_subsection_module)

  let function_names =
    list.index_map(list.reverse(mb.functions), fn(func, index) {
      #(index, func.name)
    })
    |> named_only
    |> encode_name_map
    |> encode_name_subsection(names_subsection_function)

  let types =
    list.reverse(mb.types)
    |> list.flatten

  let type_names =
    list.index_map(types, fn(t, index) { #(index, t.definition.name) })
    |> named_only
    |> encode_name_map
    |> encode_name_subsection(names_subsection_type)

  let local_names =
    list.reverse(mb.functions)
    |> list.index_map(fn(func, index) {
      let local_names =
        case func {
          FunctionImplementation(local_names:, ..) ->
            list.index_map(local_names, fn(name, index) { #(index, name) })
          _ -> []
        }
        |> named_only
      #(index, local_names)
    })
    |> indirect_named_only
    |> encode_indirect_name_map
    |> encode_name_subsection(names_subsection_local)

  let global_names =
    list.reverse(mb.globals)
    |> list.index_map(fn(t, index) { #(index, t.name) })
    |> named_only
    |> encode_name_map
    |> encode_name_subsection(names_subsection_global)

  let field_names =
    list.index_map(types, fn(t, index) {
      let field_names =
        case strip_sub_type(t) {
          Array(item_type:, ..) -> [#(0, item_type.name)]
          Func(..) -> []
          Struct(field_types:, ..) ->
            list.index_map(field_types, fn(field_type, index) {
              #(index, field_type.name)
            })
        }
        |> named_only
      #(index, field_names)
    })
    |> indirect_named_only
    |> encode_indirect_name_map
    |> encode_name_subsection(names_subsection_field)

  [
    module_name,
    function_names,
    local_names,
    type_names,
    global_names,
    field_names,
  ]
  |> bytes_tree.concat
}

fn encode_name_subsection(
  data: BytesTree,
  subsection_id: BitArray,
) -> BytesTree {
  case data == bytes_tree.new() {
    True -> data
    False -> data |> prepend_byte_size |> bytes_tree.prepend(subsection_id)
  }
}

fn named_only(lst: List(#(Int, Option(String)))) -> List(#(Int, String)) {
  list.filter_map(lst, fn(pair) {
    let #(index, name) = pair
    case name {
      None -> Error(Nil)
      Some(name) -> Ok(#(index, name))
    }
  })
}

fn indirect_named_only(
  lst: List(#(Int, List(#(Int, String)))),
) -> List(#(Int, List(#(Int, String)))) {
  list.filter(lst, fn(name_map) {
    case name_map {
      #(_, []) -> False
      _ -> True
    }
  })
}

fn encode_name_map(name_map: List(#(Int, String))) -> BytesTree {
  case name_map {
    [] -> bytes_tree.new()
    _ -> {
      list.map(name_map, fn(assoc) {
        let #(index, name) = assoc
        bytes_tree.prepend(
          prefix: leb128_encode_unsigned(index),
          to: encode_name(name),
        )
      })
      |> encode_vector
    }
  }
}

fn encode_indirect_name_map(
  indirect_name_map: List(#(Int, List(#(Int, String)))),
) -> BytesTree {
  case indirect_name_map {
    [] -> bytes_tree.new()
    _ ->
      list.map(indirect_name_map, fn(indirect_assoc) {
        let #(index, name_map) = indirect_assoc
        bytes_tree.prepend(
          prefix: leb128_encode_unsigned(index),
          to: encode_name_map(name_map),
        )
      })
      |> encode_vector
  }
}

// --------------------------------------------------------------------------- 
// WebAssembly text
// --------------------------------------------------------------------------- 

fn instr1(name, idx) {
  name <> " " <> int.to_string(idx)
}

fn instr2(name, idx1, idx2) {
  name <> " " <> int.to_string(idx1) <> " " <> int.to_string(idx2)
}

fn instr_block(name, block_type: BlockType) {
  case block_type {
    BlockEmpty -> name
    BlockValue(value_type) ->
      name <> " (result " <> value_type_to_string(value_type) <> ")"
    BlockTypeUse(type_index) ->
      name <> " (type " <> int.to_string(type_index) <> ")"
  }
}

fn instr_mem(name, memory_index) {
  name
  <> case memory_index == 0 {
    True -> ""
    False -> " " <> int.to_string(memory_index)
  }
}

fn instr_load_store(name, memory_index, offset, align) {
  instr_mem(name, memory_index)
  <> " offset="
  <> int.to_string(offset)
  <> " align="
  <> int.to_string(align)
}

fn ref_type_to_string(ref_type: RefType) {
  case ref_type {
    NonNull(heap_type) -> "(ref " <> heap_type_to_string(heap_type) <> ")"
    Nullable(heap_type) -> "(ref null " <> heap_type_to_string(heap_type) <> ")"
  }
}

pub fn instruction_to_string(instr: Instruction) -> String {
  case instr {
    // Control instructions
    Unreachable -> "unreachable"
    Nop -> "nop"
    Block(block_type) -> instr_block("block", block_type)
    Loop(block_type) -> instr_block("loop", block_type)
    If(block_type) -> instr_block("if", block_type)
    Else -> "else"
    Branch(label_index) -> instr1("br", label_index)
    BranchIf(label_index) -> instr1("br_if", label_index)
    BranchTable(label_indices:, default_label_index:) ->
      string.join(["br_table", ..list.map(label_indices, int.to_string)], " ")
      <> " "
      <> int.to_string(default_label_index)
    Return -> "return"
    Call(function_index) -> instr1("call", function_index)
    CallIndirect(table_index:, type_index:) ->
      instr1("call_indirect", table_index)
      <> "(type "
      <> int.to_string(type_index)
      <> ")"
    ReturnCall(function_index) -> instr1("return_call", function_index)
    ReturnCallIndirect(table_index:, type_index:) ->
      instr1("return_call_indirect", table_index)
      <> "(type "
      <> int.to_string(type_index)
      <> ")"
    CallRef(type_index) -> instr1("call_ref", type_index)
    ReturnCallRef(type_index) -> instr1("return_call_ref", type_index)
    BranchOnNull(label_index) -> instr1("br_on_null", label_index)
    BranchOnNonNull(label_index) -> instr1("br_on_non_null", label_index)
    BranchOnCast(label_index:, from_ref_type:, to_ref_type:) ->
      instr1("br_on_cast", label_index)
      <> " "
      <> ref_type_to_string(from_ref_type)
      <> " "
      <> ref_type_to_string(to_ref_type)
    BranchOnCastFail(label_index:, from_ref_type:, to_ref_type:) ->
      instr1("br_on_cast_fail", label_index)
      <> " "
      <> ref_type_to_string(from_ref_type)
      <> " "
      <> ref_type_to_string(to_ref_type)
    Throw(tag_index:) -> instr1("throw", tag_index)
    ThrowRef -> "throw_ref"
    TryTable(block_type:, catch:) ->
      string.join(
        [
          instr_block("try_table", block_type),
          ..list.map(catch, catch_to_string)
        ],
        " ",
      )
    End -> "end"
    //
    // Reference instructions
    RefNull(heap_type) -> "ref.null " <> heap_type_to_string(heap_type)
    RefFunc(function_index) -> instr1("ref.func", function_index)
    RefIsNull -> "ref.is_null"
    RefAsNonNull -> "ref.as_non_null"
    RefEq -> "ref.eq"
    RefTest(ref_type) -> "ref.test " <> ref_type_to_string(ref_type)
    RefCast(ref_type) -> "ref.cast " <> ref_type_to_string(ref_type)
    StructNew(type_index) -> instr1("struct.new", type_index)
    StructNewDefault(type_index) -> instr1("struct.new_default", type_index)
    StructGet(type_index, field_index) ->
      instr2("struct.get", type_index, field_index)
    StructGetS(type_index, field_index) ->
      instr2("struct.get_s", type_index, field_index)
    StructGetU(type_index, field_index) ->
      instr2("struct.get_u", type_index, field_index)
    StructSet(type_index, field_index) ->
      instr2("struct.set", type_index, field_index)
    ArrayNew(type_index) -> instr1("array.new", type_index)
    ArrayNewDefault(type_index) -> instr1("array.new_default", type_index)
    ArrayNewFixed(type_index:, size:) ->
      instr2("array.new_fixed", type_index, size)
    ArrayNewData(type_index:, data_index:) ->
      instr2("array.new_data", type_index, data_index)
    ArrayNewElem(type_index:, element_index:) ->
      instr2("array.init_elem", type_index, element_index)
    ArrayGet(type_index) -> instr1("array.get", type_index)
    ArrayGetS(type_index) -> instr1("array.get_s", type_index)
    ArrayGetU(type_index) -> instr1("array.get_u", type_index)
    ArraySet(type_index) -> instr1("array.set", type_index)
    ArrayLen -> "array.len"
    ArrayFill(type_index:) -> instr1("array.fill", type_index)
    ArrayCopy(type_index:, source_type_index:) ->
      instr2("array.copy", type_index, source_type_index)
    ArrayInitData(type_index:, data_index:) ->
      instr2("array.init_data", type_index, data_index)
    ArrayInitElem(type_index:, element_index:) ->
      instr2("array.init_elem", type_index, element_index)
    RefI31 -> "ref.i31"
    I31GetS -> "i31.get_s"
    I31GetU -> "i31.get_u"
    ExternConvertAny -> "any.convert_extern"
    AnyConvertExtern -> "extern.convert_any"
    //
    // Parametric instructions
    Drop -> "drop"
    Select(value_types) ->
      value_types
      |> list.map(fn(value_type) {
        "(result " <> value_type_to_string(value_type) <> ")"
      })
      |> string.join(" ")
      |> string.append("select ", _)
    //
    // Variable instructions
    LocalGet(local_index) -> instr1("local.get", local_index)
    LocalSet(local_index) -> instr1("local.set", local_index)
    LocalTee(local_index) -> instr1("local.tee", local_index)
    GlobalGet(global_index) -> instr1("global.get", global_index)
    GlobalSet(global_index) -> instr1("global.set", global_index)
    //
    // Table instructions
    TableGet(table_index) -> instr1("table.get", table_index)
    TableSet(table_index) -> instr1("table.set", table_index)
    TableSize(table_index) -> instr1("table.size", table_index)
    TableGrow(table_index) -> instr1("table.grow", table_index)
    TableFill(table_index) -> instr1("table.fill", table_index)
    TableCopy(table_index, source_table_index) ->
      instr2("table.copy", table_index, source_table_index)
    TableInit(table_index, element_index) ->
      instr2("table.init", table_index, element_index)
    ElemDrop(element_index) -> instr1("elem.drop", element_index)
    //
    // Memory instructions
    I32Load(memory_index, offset, align) ->
      instr_load_store("i32.load", memory_index, offset, align)
    I64Load(memory_index, offset, align) ->
      instr_load_store("i64.load", memory_index, offset, align)
    F32Load(memory_index, offset, align) ->
      instr_load_store("f32.load", memory_index, offset, align)
    F64Load(memory_index, offset, align) ->
      instr_load_store("f64.load", memory_index, offset, align)
    I32Load8S(memory_index, offset, align) ->
      instr_load_store("i32.load8_s", memory_index, offset, align)
    I32Load8U(memory_index, offset, align) ->
      instr_load_store("i32.load8_u", memory_index, offset, align)
    I32Load16S(memory_index, offset, align) ->
      instr_load_store("i32.load16_s", memory_index, offset, align)
    I32Load16U(memory_index, offset, align) ->
      instr_load_store("i32.load16_u", memory_index, offset, align)
    I64Load8S(memory_index, offset, align) ->
      instr_load_store("i64.load8_s", memory_index, offset, align)
    I64Load8U(memory_index, offset, align) ->
      instr_load_store("i64.load8_u", memory_index, offset, align)
    I64Load16S(memory_index, offset, align) ->
      instr_load_store("i64.load16_s", memory_index, offset, align)
    I64Load16U(memory_index, offset, align) ->
      instr_load_store("i64.load16_u", memory_index, offset, align)
    I64Load32S(memory_index, offset, align) ->
      instr_load_store("i64.load32_s", memory_index, offset, align)
    I64Load32U(memory_index, offset, align) ->
      instr_load_store("i64.load32_u", memory_index, offset, align)
    I32Store(memory_index, offset, align) ->
      instr_load_store("i32.store", memory_index, offset, align)
    I64Store(memory_index, offset, align) ->
      instr_load_store("i64.store", memory_index, offset, align)
    F32Store(memory_index, offset, align) ->
      instr_load_store("f32.store", memory_index, offset, align)
    F64Store(memory_index, offset, align) ->
      instr_load_store("f64.store", memory_index, offset, align)
    I32Store8(memory_index, offset, align) ->
      instr_load_store("i32.store8", memory_index, offset, align)
    I32Store16(memory_index, offset, align) ->
      instr_load_store("i32.store16", memory_index, offset, align)
    I64Store8(memory_index, offset, align) ->
      instr_load_store("i64.store8", memory_index, offset, align)
    I64Store16(memory_index, offset, align) ->
      instr_load_store("i64.store16", memory_index, offset, align)
    I64Store32(memory_index, offset, align) ->
      instr_load_store("i64.store32", memory_index, offset, align)
    MemorySize(memory_index) -> instr_mem("memory.size", memory_index)
    MemoryGrow(memory_index) -> instr_mem("memory.grow", memory_index)
    MemoryFill(memory_index) -> instr_mem("memory.fill", memory_index)
    MemoryCopy(memory_index, source_memory_index) -> {
      instr_mem("memory.copy", memory_index)
      <> case source_memory_index == 0 {
        True -> ""
        False -> " " <> int.to_string(source_memory_index)
      }
    }
    MemoryInit(memory_index:, data_index:) -> {
      instr_mem("memory.init", memory_index) <> " " <> int.to_string(data_index)
    }
    DataDrop(data_index) -> instr1("data.drop", data_index)
    //
    // Numeric instructions
    I32Const(value) -> "i32.const " <> int.to_string(value.int)
    I64Const(value) -> "i64.const " <> int.to_string(value.int)
    F32Const(value) -> "f32.const " <> wasm_float_to_string(value)
    F64Const(value) -> "f64.const " <> wasm_float_to_string(value)
    I32EqZ -> "i32.eqz"
    I32Eq -> "i32.eq"
    I32NE -> "i32.ne"
    I32LtS -> "i32.lt_s"
    I32LtU -> "i32.lt_u"
    I32GtS -> "i32.gt_s"
    I32GtU -> "i32.gt_u"
    I32LeS -> "i32.le_s"
    I32LeU -> "i32.le_u"
    I32GeS -> "i32.ge_s"
    I32GeU -> "i32.ge_u"
    I64EqZ -> "i64.eqz"
    I64Eq -> "i64.eq"
    I64NE -> "i64.ne"
    I64LtS -> "i64.lt_s"
    I64LtU -> "i64.lt_u"
    I64GtS -> "i64.gt_s"
    I64GtU -> "i64.gt_u"
    I64LeS -> "i64.le_s"
    I64LeU -> "i64.le_u"
    I64GeS -> "i64.ge_s"
    I64GeU -> "i64.ge_u"
    F32Eq -> "f32.eq"
    F32NE -> "f32.ne"
    F32Lt -> "f32.lt"
    F32Gt -> "f32.gt"
    F32Le -> "f32.le"
    F32Ge -> "f32.ge"
    F64Eq -> "f64.eq"
    F64NE -> "f64.ne"
    F64Lt -> "f64.lt"
    F64Gt -> "f64.gt"
    F64Le -> "f64.le"
    F64Ge -> "f64.ge"
    I32CntLZ -> "i32.clz"
    I32CntTZ -> "i32.ctz"
    I32PopCnt -> "i32.popcnt"
    I32Extend8S -> "i32.extend8_s"
    I32Extend16S -> "i32.extend16_s"
    I32Add -> "i32.add"
    I32Sub -> "i32.sub"
    I32Mul -> "i32.mul"
    I32DivS -> "i32.div_s"
    I32DivU -> "i32.div_u"
    I32RemS -> "i32.rem_s"
    I32RemU -> "i32.rem_u"
    I32And -> "i32.and"
    I32Or -> "i32.or"
    I32Xor -> "i32.xor"
    I32ShL -> "i32.shl"
    I32ShRS -> "i32.shr_s"
    I32ShRU -> "i32.shr_u"
    I32RotL -> "i32.rotl"
    I32RotR -> "i32.rotr"
    I64CntLZ -> "i64.clz"
    I64CntTZ -> "i64.ctz"
    I64PopCnt -> "i64.popcnt"
    I64Extend8S -> "i64.extend8_s"
    I64Extend16S -> "i64.extend16_s"
    I64Extend32S -> "i64.extend32_s"
    I64Add -> "i64.add"
    I64Sub -> "i64.sub"
    I64Mul -> "i64.mul"
    I64DivS -> "i64.div_s"
    I64DivU -> "i64.div_u"
    I64RemS -> "i64.rem_s"
    I64RemU -> "i64.rem_u"
    I64And -> "i64.and"
    I64Or -> "i64.or"
    I64Xor -> "i64.xor"
    I64ShL -> "i64.shl"
    I64ShRS -> "i64.shr_s"
    I64ShRU -> "i64.shr_u"
    I64RotL -> "i64.rotl"
    I64RotR -> "i64.rotr"
    F32Abs -> "f32.abs"
    F32Neg -> "f32.neg"
    F32Ceil -> "f32.ceil"
    F32Floor -> "f32.floor"
    F32Trunc -> "f32.trunc"
    F32Nearest -> "f32.nearest"
    F32Sqrt -> "f32.sqrt"
    F32Add -> "f32.add"
    F32Sub -> "f32.sub"
    F32Mul -> "f32.mul"
    F32Div -> "f32.div"
    F32Min -> "f32.min"
    F32Max -> "f32.max"
    F32CopySign -> "f32.copysign"
    F64Abs -> "f64.abs"
    F64Neg -> "f64.neg"
    F64Ceil -> "f64.ceil"
    F64Floor -> "f64.floor"
    F64Trunc -> "f64.trunc"
    F64Nearest -> "f64.nearest"
    F64Sqrt -> "f64.sqrt"
    F64Add -> "f64.add"
    F64Sub -> "f64.sub"
    F64Mul -> "f64.mul"
    F64Div -> "f64.div"
    F64Min -> "f64.min"
    F64Max -> "f64.max"
    F64CopySign -> "f64.copysign"
    I32WrapI64 -> "i32.wrap_i64"
    I32TruncF32S -> "i32.trunc_f32_s"
    I32TruncF32U -> "i32.trunc_f32_u"
    I32TruncF64S -> "i32.trunc_f64_s"
    I32TruncF64U -> "i32.trunc_f64_u"
    I32TruncSatF32S -> "i32.trunc_sat_f32_s"
    I32TruncSatF32U -> "i32.trunc_sat_f32_u"
    I32TruncSatF64S -> "i32.trunc_sat_f64_s"
    I32TruncSatF64U -> "i32.trunc_sat_f64_u"
    I64ExtendI32S -> "i64.extend_i32_s"
    I64ExtendI32U -> "i64.extend_i32_u"
    I64TruncF32S -> "i64.trunc_f32_s"
    I64TruncF32U -> "i64.trunc_f32_u"
    I64TruncF64S -> "i64.trunc_f64_s"
    I64TruncF64U -> "i64.trunc_f64_u"
    I64TruncSatF32S -> "i64.trunc_sat_f32_s"
    I64TruncSatF32U -> "i64.trunc_sat_f32_u"
    I64TruncSatF64S -> "i64.trunc_sat_f64_s"
    I64TruncSatF64U -> "i64.trunc_sat_f64_u"
    F32DemoteF64 -> "f32.demote_f64"
    F32ConvertI32S -> "f32.convert_i32_s"
    F32ConvertI32U -> "f32.convert_i32_u"
    F32ConvertI64S -> "f32.convert_i64_s"
    F32ConvertI64U -> "f32.convert_i64_u"
    F64PromoteF32 -> "f64.promote_f32"
    F64ConvertI32S -> "f64.convert_i32_s"
    F64ConvertI32U -> "f64.convert_i32_u"
    F64ConvertI64S -> "f64.convert_i64_s"
    F64ConvertI64U -> "f64.convert_i64_u"
    I32ReinterpretF32 -> "i32.reinterpret_f32"
    I64ReinterpretF64 -> "i64.reinterpret_f64"
    F32ReinterpretI32 -> "f32.reinterpret_i32"
    F64ReinterpretI64 -> "f64.reinterpret_i64"
    //
    // Vector instructions
    // TODO: vector instructions
  }
}

fn wasm_float_to_string(f: WasmFloat) -> String {
  case f {
    Finite(value:) -> float.to_string(value)
    Infinity(sign:) -> sign_to_string(sign) <> "inf"
    NaN(sign:, payload:) ->
      sign_to_string(sign) <> "nan:0x" <> int.to_base16(payload)
  }
}

fn sign_to_string(sign: Sign) -> String {
  case sign {
    Positive -> ""
    Negative -> "-"
  }
}

fn catch_to_string(catch: Catch) -> String {
  "("
  <> case catch {
    Catch(tag_index:, label_index:) -> instr2("catch", tag_index, label_index)
    CatchRef(tag_index:, label_index:) ->
      instr2("catch_ref", tag_index, label_index)
    CatchAll(label_index:) -> instr1("catch_all", label_index)
    CatchAllRef(label_index:) -> instr1("catch_all_ref", label_index)
  }
  <> ")"
}

fn indent(lines: List(String), by: String) -> String {
  list.map(lines, fn(line) { by <> line })
  |> string.join("\n")
}

/// Convert a function definition to a WebAssembly Text (WAT) string.
/// This is useful e.g. for snapshot testing.
/// The output is intentionally close to the binary format, rather than
/// optimized for human readability. For examples, instructions are not
/// displayed in folded form.
///
/// The output for a FunctionImplementation may look as follows:
/// ```
/// (func (type 0)
///   local.get 0
///   local.get 1
///   i32.add)
/// ```
///
/// While the output for a FunctionImport may look like this:
/// ```
/// (import
///   "util" "strlen"
///   (func (type 1)))
/// ````
///
/// Finally, for FunctionMissing, the output is not valid WAT:
/// ```
/// (func (type 0)
///   ...)
/// ```
pub fn function_to_string(def: FunctionDefinition) -> String {
  let open = "(func " <> "(type " <> int.to_string(def.type_index) <> ")"
  case def {
    FunctionImplementation(local_names:, locals:, code:, ..) -> {
      // drop the final "end"
      // TODO: consider changing API so final 'end' is implicit
      let code =
        list.split(code, list.length(code) - 1)
        |> pair.first
        |> list.map(instruction_to_string)
      let locals =
        list.zip(local_names, locals)
        |> list.map(fn(local) {
          let #(_name, vt) = local
          "(local " <> value_type_to_string(vt) <> ")"
        })
      let body = list.append(locals, code) |> indent("  ")
      open <> "\n" <> body <> ")"
    }
    FunctionImport(from:, ..) ->
      "(import \n  \""
      <> from.module
      <> "\" \""
      <> from.name
      <> "\"\n  "
      <> open
      <> "))"
    FunctionMissing(..) -> open <> "\n  ...\n)"
  }
}

// --------------------------------------------------------------------------- 
// WebAssembly binary codes
// --------------------------------------------------------------------------- 

const section_custom = <<0>>

const section_type = <<1>>

const section_import = <<2>>

const section_func = <<3>>

const section_table = <<4>>

const section_memory = <<5>>

const section_global = <<6>>

const section_export = <<7>>

const section_start = <<8>>

const section_elem = <<9>>

const section_code = <<10>>

const section_data = <<11>>

const section_data_count = <<12>>

const section_tag = <<13>>

const names_subsection_module = <<0>>

const names_subsection_function = <<1>>

const names_subsection_local = <<2>>

const names_subsection_type = <<4>>

const names_subsection_global = <<7>>

const names_subsection_field = <<10>>

const code_transport_function = <<0x00>>

const code_transport_table = <<0x01>>

const code_transport_memory = <<0x02>>

const code_transport_global = <<0x03>>

const code_transport_tag = <<0x04>>

const code_type_i32 = <<0x7f>>

const code_type_i64 = <<0x7e>>

const code_type_f32 = <<0x7d>>

const code_type_f64 = <<0x7c>>

const code_type_v128 = <<0x7b>>

const code_type_i16 = <<0x77>>

const code_type_i8 = <<0x78>>

const code_type_abs_exn = <<0x69>>

const code_type_abs_array = <<0x6a>>

const code_type_abs_struct = <<0x6b>>

const code_type_abs_i31 = <<0x6c>>

const code_type_abs_eq = <<0x6d>>

const code_type_abs_any = <<0x6e>>

const code_type_abs_extern = <<0x6f>>

const code_type_abs_func = <<0x70>>

const code_type_abs_none = <<0x71>>

const code_type_abs_noextern = <<0x72>>

const code_type_abs_nofunc = <<0x73>>

const code_type_abs_noexn = <<0x74>>

const code_ref_non_null = <<0x64>>

const code_ref_nullable = <<0x63>>

const code_type_func = <<0x60>>

const code_type_struct = <<0x5f>>

const code_type_array = <<0x5e>>

const code_type_rec = <<0x4e>>

const code_type_sub_final = <<0x4f>>

const code_type_sub_open = <<0x50>>

const code_type_empty = <<0x40>>

const code_const = <<0x00>>

const code_var = <<0x01>>

const code_instr_unreachable = <<0x00>>

const code_instr_nop = <<0x01>>

const code_instr_block = <<0x02>>

const code_instr_loop = <<0x03>>

const code_instr_if = <<0x04>>

const code_instr_else = <<0x05>>

const code_instr_throw = <<0x08>>

const code_instr_throw_ref = <<0x0a>>

const code_instr_end = <<0x0b>>

const code_instr_branch = <<0x0c>>

const code_instr_branch_if = <<0x0d>>

const code_instr_branch_table = <<0x0e>>

const code_instr_return = <<0x0f>>

const code_instr_call = <<0x10>>

const code_instr_call_indirect = <<0x11>>

const code_instr_return_call = <<0x12>>

const code_instr_return_call_indirect = <<0x13>>

const code_instr_call_ref = <<0x14>>

const code_instr_return_call_ref = <<0x15>>

const code_instr_try_table = <<0x1f>>

const code_instr_branch_on_null = <<0xd5>>

const code_instr_branch_on_non_null = <<0xd6>>

const code_instr_branch_on_cast = <<0xfb, 24>>

const code_instr_branch_on_cast_fail = <<0xfb, 25>>

const code_instr_drop = <<0x1a>>

const code_instr_select = <<0x1b>>

const code_instr_select_typed = <<0x1c>>

const code_instr_local_get = <<0x20>>

const code_instr_local_set = <<0x21>>

const code_instr_local_tee = <<0x22>>

const code_instr_global_get = <<0x23>>

const code_instr_global_set = <<0x24>>

const code_instr_table_get = <<0x25>>

const code_instr_table_set = <<0x26>>

const code_instr_table_init = <<0xFC, 12>>

const code_instr_elem_drop = <<0xFC, 13>>

const code_instr_table_copy = <<0xFC, 14>>

const code_instr_table_grow = <<0xFC, 15>>

const code_instr_table_size = <<0xFC, 16>>

const code_instr_table_fill = <<0xFC, 17>>

const code_instr_i32_load = <<0x28>>

const code_instr_i64_load = <<0x29>>

const code_instr_f32_load = <<0x2a>>

const code_instr_f64_load = <<0x2b>>

const code_instr_i32_load8_s = <<0x2c>>

const code_instr_i32_load8_u = <<0x2d>>

const code_instr_i32_load16_s = <<0x2e>>

const code_instr_i32_load16_u = <<0x2f>>

const code_instr_i64_load8_s = <<0x30>>

const code_instr_i64_load8_u = <<0x31>>

const code_instr_i64_load16_s = <<0x32>>

const code_instr_i64_load16_u = <<0x33>>

const code_instr_i64_load32_s = <<0x34>>

const code_instr_i64_load32_u = <<0x35>>

const code_instr_i32_store = <<0x36>>

const code_instr_i64_store = <<0x37>>

const code_instr_f32_store = <<0x38>>

const code_instr_f64_store = <<0x39>>

const code_instr_i32_store8 = <<0x3a>>

const code_instr_i32_store16 = <<0x3b>>

const code_instr_i64_store8 = <<0x3c>>

const code_instr_i64_store16 = <<0x3d>>

const code_instr_i64_store32 = <<0x3e>>

const code_instr_memory_size = <<0x3f>>

const code_instr_memory_grow = <<0x40>>

// 0xFC 11:u32
const code_instr_memory_fill = <<0xfc, 0x0b>>

// 0xFC 10:u32
const code_instr_memory_copy = <<0xfc, 0x0a>>

// 0xFC 8:u32
const code_instr_memory_init = <<0xfc, 0x08>>

// 0xFC 9:u32
const code_instr_data_drop = <<0xfc, 0x09>>

const code_instr_i32_const = <<0x41>>

const code_instr_i64_const = <<0x42>>

const code_instr_f32_const = <<0x43>>

const code_instr_f64_const = <<0x44>>

const code_instr_i32_eq_z = <<0x45>>

const code_instr_i32_eq = <<0x46>>

const code_instr_i32_ne = <<0x47>>

const code_instr_i32_lt_s = <<0x48>>

const code_instr_i32_lt_u = <<0x49>>

const code_instr_i32_gt_s = <<0x4a>>

const code_instr_i32_gt_u = <<0x4b>>

const code_instr_i32_le_s = <<0x4c>>

const code_instr_i32_le_u = <<0x4d>>

const code_instr_i32_ge_s = <<0x4e>>

const code_instr_i32_ge_u = <<0x4f>>

const code_instr_i64_eq_z = <<0x50>>

const code_instr_i64_eq = <<0x51>>

const code_instr_i64_ne = <<0x52>>

const code_instr_i64_lt_s = <<0x53>>

const code_instr_i64_lt_u = <<0x54>>

const code_instr_i64_gt_s = <<0x55>>

const code_instr_i64_gt_u = <<0x56>>

const code_instr_i64_le_s = <<0x57>>

const code_instr_i64_le_u = <<0x58>>

const code_instr_i64_ge_s = <<0x59>>

const code_instr_i64_ge_u = <<0x5a>>

const code_instr_f32_eq = <<0x5b>>

const code_instr_f32_ne = <<0x5c>>

const code_instr_f32_lt = <<0x5d>>

const code_instr_f32_gt = <<0x5e>>

const code_instr_f32_le = <<0x5f>>

const code_instr_f32_ge = <<0x60>>

const code_instr_f64_eq = <<0x61>>

const code_instr_f64_ne = <<0x62>>

const code_instr_f64_lt = <<0x63>>

const code_instr_f64_gt = <<0x64>>

const code_instr_f64_le = <<0x65>>

const code_instr_f64_ge = <<0x66>>

const code_instr_i32_cnt_lz = <<0x67>>

const code_instr_i32_cnt_tz = <<0x68>>

const code_instr_i32_pop_cnt = <<0x69>>

const code_instr_i32_add = <<0x6a>>

const code_instr_i32_sub = <<0x6b>>

const code_instr_i32_mul = <<0x6c>>

const code_instr_i32_div_s = <<0x6d>>

const code_instr_i32_div_u = <<0x6e>>

const code_instr_i32_rem_s = <<0x6f>>

const code_instr_i32_rem_u = <<0x70>>

const code_instr_i32_and = <<0x71>>

const code_instr_i32_or = <<0x72>>

const code_instr_i32_xor = <<0x73>>

const code_instr_i32_sh_l = <<0x74>>

const code_instr_i32_sh_r_s = <<0x75>>

const code_instr_i32_sh_r_u = <<0x76>>

const code_instr_i32_rot_l = <<0x77>>

const code_instr_i32_rot_r = <<0x78>>

const code_instr_i64_cnt_lz = <<0x79>>

const code_instr_i64_cnt_tz = <<0x7a>>

const code_instr_i64_pop_cnt = <<0x7b>>

const code_instr_i64_add = <<0x7c>>

const code_instr_i64_sub = <<0x7d>>

const code_instr_i64_mul = <<0x7e>>

const code_instr_i64_div_s = <<0x7f>>

const code_instr_i64_div_u = <<0x80>>

const code_instr_i64_rem_s = <<0x81>>

const code_instr_i64_rem_u = <<0x82>>

const code_instr_i64_and = <<0x83>>

const code_instr_i64_or = <<0x84>>

const code_instr_i64_xor = <<0x85>>

const code_instr_i64_sh_l = <<0x86>>

const code_instr_i64_sh_r_s = <<0x87>>

const code_instr_i64_sh_r_u = <<0x88>>

const code_instr_i64_rot_l = <<0x89>>

const code_instr_i64_rot_r = <<0x8a>>

const code_instr_f32_abs = <<0x8b>>

const code_instr_f32_neg = <<0x8c>>

const code_instr_f32_ceil = <<0x8d>>

const code_instr_f32_floor = <<0x8e>>

const code_instr_f32_trunc = <<0x8f>>

const code_instr_f32_nearest = <<0x90>>

const code_instr_f32_sqrt = <<0x91>>

const code_instr_f32_add = <<0x92>>

const code_instr_f32_sub = <<0x93>>

const code_instr_f32_mul = <<0x94>>

const code_instr_f32_div = <<0x95>>

const code_instr_f32_min = <<0x96>>

const code_instr_f32_max = <<0x97>>

const code_instr_f32_copy_sign = <<0x98>>

const code_instr_f64_abs = <<0x99>>

const code_instr_f64_neg = <<0x9a>>

const code_instr_f64_ceil = <<0x9b>>

const code_instr_f64_floor = <<0x9c>>

const code_instr_f64_trunc = <<0x9d>>

const code_instr_f64_nearest = <<0x9e>>

const code_instr_f64_sqrt = <<0x9f>>

const code_instr_f64_add = <<0xa0>>

const code_instr_f64_sub = <<0xa1>>

const code_instr_f64_mul = <<0xa2>>

const code_instr_f64_div = <<0xa3>>

const code_instr_f64_min = <<0xa4>>

const code_instr_f64_max = <<0xa5>>

const code_instr_f64_copy_sign = <<0xa6>>

const code_instr_i32_wrap_i64 = <<0xa7>>

const code_instr_i32_trunc_f32_s = <<0xa8>>

const code_instr_i32_trunc_f32_u = <<0xa9>>

const code_instr_i32_trunc_f64_s = <<0xaa>>

const code_instr_i32_trunc_f64_u = <<0xab>>

const code_instr_i64_extend_i32_s = <<0xac>>

const code_instr_i64_extend_i32_u = <<0xad>>

const code_instr_i64_trunc_f32_s = <<0xae>>

const code_instr_i64_trunc_f32_u = <<0xaf>>

const code_instr_i64_trunc_f64_s = <<0xb0>>

const code_instr_i64_trunc_f64_u = <<0xb1>>

const code_instr_f32_convert_i32_s = <<0xb2>>

const code_instr_f32_convert_i32_u = <<0xb3>>

const code_instr_f32_convert_i64_s = <<0xb4>>

const code_instr_f32_convert_i64_u = <<0xb5>>

const code_instr_f32_demote_f64 = <<0xb6>>

const code_instr_f64_convert_i32_s = <<0xb7>>

const code_instr_f64_convert_i32_u = <<0xb8>>

const code_instr_f64_convert_i64_s = <<0xb9>>

const code_instr_f64_convert_i64_u = <<0xba>>

const code_instr_f64_promote_f32 = <<0xbb>>

const code_instr_i32_reinterpret_f32 = <<0xbc>>

const code_instr_i64_reinterpret_f64 = <<0xbd>>

const code_instr_f32_reinterpret_i32 = <<0xbe>>

const code_instr_f64_reinterpret_i64 = <<0xbf>>

const code_instr_i32_extend8_s = <<0xc0>>

const code_instr_i32_extend16_s = <<0xc1>>

const code_instr_i64_extend8_s = <<0xc2>>

const code_instr_i64_extend16_s = <<0xc3>>

const code_instr_i64_extend32_s = <<0xc4>>

const code_instr_i32_trunc_sat_f32_s = <<0xfc, 0>>

const code_instr_i32_trunc_sat_f32_u = <<0xfc, 1>>

const code_instr_i32_trunc_sat_f64_s = <<0xfc, 2>>

const code_instr_i32_trunc_sat_f64_u = <<0xfc, 3>>

const code_instr_i64_trunc_sat_f32_s = <<0xfc, 4>>

const code_instr_i64_trunc_sat_f32_u = <<0xfc, 5>>

const code_instr_i64_trunc_sat_f64_s = <<0xfc, 6>>

const code_instr_i64_trunc_sat_f64_u = <<0xfc, 7>>

const code_instr_ref_null = <<0xd0>>

const code_instr_ref_is_null = <<0xd1>>

const code_instr_ref_func = <<0xd2>>

const code_instr_ref_eq = <<0xd3>>

const code_instr_ref_as_non_null = <<0xd4>>

const code_instr_struct_new = <<0xfb, 0>>

const code_instr_struct_new_default = <<0xfb, 1>>

const code_instr_struct_get = <<0xfb, 2>>

const code_instr_struct_get_s = <<0xfb, 3>>

const code_instr_struct_get_u = <<0xfb, 4>>

const code_instr_struct_set = <<0xfb, 5>>

const code_instr_array_new = <<0xfb, 6>>

const code_instr_array_new_default = <<0xfb, 7>>

const code_instr_array_new_fixed = <<0xfb, 8>>

const code_instr_array_new_data = <<0xfb, 9>>

const code_instr_array_new_elem = <<0xfb, 10>>

const code_instr_array_get = <<0xfb, 11>>

const code_instr_array_get_s = <<0xfb, 12>>

const code_instr_array_get_u = <<0xfb, 13>>

const code_instr_array_set = <<0xfb, 14>>

const code_instr_array_len = <<0xfb, 15>>

const code_instr_array_fill = <<0xfb, 16>>

const code_instr_array_copy = <<0xfb, 17>>

const code_instr_array_init_data = <<0xfb, 18>>

const code_instr_array_init_elem = <<0xfb, 19>>

const code_instr_ref_test_nonnull = <<0xfb, 20>>

const code_instr_ref_test_nullable = <<0xfb, 21>>

const code_instr_ref_cast_nonnull = <<0xfb, 22>>

const code_instr_ref_cast_nullable = <<0xfb, 23>>

const code_instr_any_convert_extern = <<0xfb, 26>>

const code_instr_extern_convert_any = <<0xfb, 27>>

const code_instr_ref_i31 = <<0xfb, 28>>

const code_instr_i31_get_s = <<0xfb, 29>>

const code_instr_i31_get_u = <<0xfb, 30>>
