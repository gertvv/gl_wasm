/// Defined types for type validation.
/// These are not representable in the binary or text format.
import gleam/bool
import gleam/dict.{type Dict}
import gleam/list
import gleam/result

// ValueType extended with Bottom
pub type ValueType {
  I32
  I64
  F32
  F64
  V128
  Ref(ref: RefType)
  ValueBottom
}

// HeapType extended with Bottom and replacing HeapType by HeapDef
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
  HeapBottom
  HeapDef(def: DefType)
}

pub type RefType {
  NonNull(heap: HeapType)
  Nullable(heap: HeapType)
}

pub type PackedType {
  I8
  I16
}

pub type FieldType {
  PackedType(mutable: Mutability, packed_type: PackedType)
  ValueType(mutable: Mutability, value_type: ValueType)
}

pub type Mutability {
  Mutable
  Immutable
}

pub type CompositeType {
  Func(params: List(ValueType), result: List(ValueType))
  Array(item_type: FieldType)
  Struct(field_types: List(FieldType))
}

pub type SubType {
  SubOpen(super_types: List(DefType), definition: CompositeType)
  SubFinal(super_types: List(DefType), definition: CompositeType)
}

// Unlike in the specification, we define a DefType by reference to a RecType index,
// since we cannot express cyclic references via recursive types.
pub type DefType {
  DefType(rec: Int, proj: Int)
}

pub opaque type Context {
  // Context for closing defined types
  //  - `rec`: distinct/unique recursion groups
  //  - `def`: maps nominal type indices to their DefType
  Context(rec: Dict(Int, List(SubType)), def: Dict(Int, DefType))
}

pub fn new_context() {
  Context(dict.new(), dict.new())
}

// Add a recursive type group, creating a DefType for each member.
//  - `ctx`: the context of previously defined types.
//  - `rec`: the new recursive type group.
// Use the index `-1` to reference types within the type group being added.
pub fn add_rec_group(ctx: Context, rec: List(SubType)) -> Result(Context, Nil) {
  use <- bool.guard(!valid(ctx, rec), Error(Nil))
  let next_nom_idx = dict.size(ctx.def)
  // determine if the new group is equivalent to any existing group
  let exist =
    dict.fold(ctx.rec, Error(Nil), fn(res, ex_idx, ex_rec) {
      use <- bool.guard(result.is_ok(res), res)
      case !occurs(rec, ex_idx) && ex_rec == sub(rec, ex_idx) {
        True -> Ok(#(ex_idx, ex_rec))
        False -> Error(Nil)
      }
    })
  let #(ctx, idx, rec) = case exist {
    Ok(#(idx, rec)) -> #(ctx, idx, rec)
    Error(_) -> {
      let idx = dict.size(ctx.def)
      let rec = sub(rec, idx)
      #(Context(..ctx, rec: dict.insert(ctx.rec, idx, rec)), idx, rec)
    }
  }
  let def =
    list.index_fold(rec, ctx.def, fn(def, _, sub_idx) {
      dict.insert(def, next_nom_idx + sub_idx, DefType(idx, sub_idx))
    })
  Ok(Context(..ctx, def:))
}

/// Get the defined type corresponding to a nominal type.
pub fn get_def_type(ctx: Context, idx: Int) -> Result(DefType, Nil) {
  dict.get(ctx.def, idx)
}

/// Unroll a defined type.
pub fn unroll(ctx: Context, def: DefType) -> Result(SubType, Nil) {
  use rec <- result.try(dict.get(ctx.rec, def.rec))
  list.drop(rec, def.proj) |> list.first
}

/// Substitute the placeholder `rec` index, `-1`, for a concrete `rec` index.
fn sub(rec: List(SubType), idx: Int) -> List(SubType) {
  list.map(rec, fn(sub) {
    let super_types = list.map(sub.super_types, sub_def_type(_, idx))
    let definition = sub_composite_type(sub.definition, idx)
    case sub {
      SubOpen(..) -> SubOpen(super_types:, definition:)
      SubFinal(..) -> SubFinal(super_types:, definition:)
    }
  })
}

fn sub_def_type(dt: DefType, idx: Int) -> DefType {
  DefType(..dt, rec: case dt.rec {
    -1 -> idx
    n -> n
  })
}

fn sub_composite_type(ct: CompositeType, idx: Int) -> CompositeType {
  case ct {
    Func(params:, result:) ->
      Func(
        params: list.map(params, sub_value_type(_, idx)),
        result: list.map(result, sub_value_type(_, idx)),
      )
    Array(item_type:) -> Array(sub_field_type(item_type, idx))
    Struct(field_types:) ->
      Struct(list.map(field_types, sub_field_type(_, idx)))
  }
}

fn sub_field_type(ft: FieldType, idx: Int) -> FieldType {
  case ft {
    PackedType(..) -> ft
    ValueType(mutable:, value_type:) ->
      ValueType(mutable:, value_type: sub_value_type(value_type, idx))
  }
}

fn sub_value_type(vt: ValueType, idx: Int) -> ValueType {
  case vt {
    Ref(ref: NonNull(heap:)) -> Ref(NonNull(sub_heap_type(heap, idx)))
    Ref(ref: Nullable(heap:)) -> Ref(Nullable(sub_heap_type(heap, idx)))
    _ -> vt
  }
}

fn sub_heap_type(ht: HeapType, idx: Int) -> HeapType {
  case ht {
    HeapDef(def:) -> HeapDef(sub_def_type(def, idx))
    _ -> ht
  }
}

/// Determine if the new recursive type group is valid relative to the existing context.
fn valid(ctx: Context, rec: List(SubType)) -> Bool {
  list.all(rec, fn(sub) {
    list.all(sub.super_types, valid_def_type(ctx, rec, _))
    && valid_composite_type(ctx, rec, sub.definition)
  })
}

fn valid_def_type(ctx: Context, rec: List(SubType), def: DefType) -> Bool {
  // find the recursive type group being referenced
  let rec = case def.rec {
    -1 -> Ok(rec)
    n -> dict.get(ctx.rec, n)
  }
  // check if the given group contains the projected type
  case rec {
    Ok(rec) -> def.proj >= 0 && def.proj < list.length(rec)
    Error(_) -> False
  }
}

fn valid_composite_type(
  ctx: Context,
  rec: List(SubType),
  ct: CompositeType,
) -> Bool {
  case ct {
    Func(params:, result:) ->
      list.all(list.append(params, result), valid_value_type(ctx, rec, _))
    Array(item_type:) -> valid_field_type(ctx, rec, item_type)
    Struct(field_types:) -> list.all(field_types, valid_field_type(ctx, rec, _))
  }
}

fn valid_field_type(ctx: Context, rec: List(SubType), ft: FieldType) -> Bool {
  case ft {
    PackedType(..) -> True
    ValueType(value_type:, ..) -> valid_value_type(ctx, rec, value_type)
  }
}

fn valid_value_type(ctx: Context, rec: List(SubType), vt: ValueType) -> Bool {
  case vt {
    I32 | I64 | F32 | F64 | V128 -> True
    Ref(ref:) -> valid_heap_type(ctx, rec, ref.heap)
    ValueBottom -> True
  }
}

fn valid_heap_type(ctx: Context, rec: List(SubType), ht: HeapType) -> Bool {
  case ht {
    HeapAny
    | HeapEq
    | HeapI31
    | HeapStruct
    | HeapArray
    | HeapNone
    | HeapFunc
    | HeapNoFunc
    | HeapExtern
    | HeapNoExtern
    | HeapExn
    | HeapNoExn -> True
    HeapBottom -> True
    HeapDef(def:) -> valid_def_type(ctx, rec, def)
  }
}

fn occurs(rec: List(SubType), ex_idx: Int) -> Bool {
  list.any(rec, occurs_sub_type(_, ex_idx))
}

fn occurs_sub_type(st: SubType, idx: Int) -> Bool {
  list.any(st.super_types, occurs_deftype(_, idx))
  || occurs_composite_type(st.definition, idx)
}

fn occurs_composite_type(ct: CompositeType, idx: Int) -> Bool {
  case ct {
    Func(params:, result:) ->
      list.any(params, occurs_value_type(_, idx))
      || list.any(result, occurs_value_type(_, idx))
    Array(item_type:) -> occurs_field_type(item_type, idx)
    Struct(field_types:) -> list.any(field_types, occurs_field_type(_, idx))
  }
}

fn occurs_field_type(ft: FieldType, idx: Int) -> Bool {
  case ft {
    PackedType(..) -> False
    ValueType(value_type:, ..) -> occurs_value_type(value_type, idx)
  }
}

fn occurs_value_type(vt: ValueType, idx: Int) -> Bool {
  case vt {
    Ref(ref: NonNull(heap:)) | Ref(ref: Nullable(heap:)) ->
      occurs_heap_type(heap, idx)
    _ -> False
  }
}

fn occurs_heap_type(ht: HeapType, idx: Int) -> Bool {
  case ht {
    HeapDef(def:) -> occurs_deftype(def, idx)
    _ -> False
  }
}

fn occurs_deftype(dt: DefType, idx: Int) -> Bool {
  dt.rec == idx
}
