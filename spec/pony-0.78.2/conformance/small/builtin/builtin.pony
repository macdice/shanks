primitive U8 is Real[U8]
  new create(a: U8 = 0) => a
  fun mul(a: U8): U8 => this * a
primitive I8 is Real[I8]  new create(a: I8 = 0) => a
  fun neg(): I8 => -this
primitive U16 is Real[U16]  new create(a: U16 = 0) => a
primitive I16 is Real[I16]  new create(a: I16 = 0) => a
  fun neg(): I16 => -this
  fun mul(a: I16): I16 => this * a
primitive U32 is Real[U32]  new create(a: U32 = 0) => a
primitive I32 is Real[I32]  new create(a: I32 = 0) => a
  fun neg(): I32 => -this
  fun mul(a: I32): I32 => this * a
primitive U64 is Real[U64]  new create(a: U64 = 0) => a
  fun op_xor(a: U64): U64 => this xor a
  fun add(a: U64): U64 => this + a
  fun lt(a: U64): Bool => this < a
primitive I64 is Real[I64]  new create(a: I64 = 0) => a
  fun neg():I64 => -this
  fun mul(a: I64): I64 => this * a
  fun op_or(a: I64): I64 => this or a
  fun op_and(a: I64): I64 => this and a
  fun op_xor(a: I64): I64 => this xor a
primitive U128 is Real[U128]  new create(a: U128 = 0) => a
  fun mul(a: U128): U128 => this * a
  fun div(a: U128): U128 => this / a
primitive I128 is Real[I128]  new create(a: I128 = 0) => a
  fun neg(): I128 => -this
primitive ULong is Real[ULong]  new create(a: ULong = 0) => a
primitive ILong is Real[ILong]  new create(a: ILong = 0) => a
  fun neg(): ILong => -this
primitive USize is Real[USize]  new create(a: USize = 0) => a
  fun u64(): U64 => compile_intrinsic
  fun op_xor(a: USize): USize => this xor a
primitive ISize is Real[ISize]  new create(a: ISize = 0) => a
  fun neg(): ISize => -this
primitive F32 is Real[F32]  new create(a: F32 = 0) => a
primitive F64 is Real[F64]  new create(a: F64 = 0) => a
type Number is (Signed | Unsigned | Float)
type Signed is (I8 | I16 | I32 | I64 | I128 | ILong | ISize)
type Unsigned is (U8 | U16 | U32 | U64 | U128 | ULong | USize)
type Float is (F32 | F64)
trait val Real[A: Real[A] val]
class val Env
  new _create(argc: U32, argv: Pointer[Pointer[U8]] val,
    envp: Pointer[Pointer[U8]] val)
  => None
primitive None
interface tag Any
primitive Bool
  new create(a: Bool) => a
  fun op_and(a: Bool): Bool => this and a
  fun op_not(): Bool => not this
class val String
struct Pointer[A]
  new create() => compile_intrinsic
  fun tag is_null(): Bool => compile_intrinsic
interface Seq[A]
  fun apply(index: USize): this->A ?
class ArrayValues[A]
  fun ref has_next(): Bool => false
  fun ref next(): A ? => error
class Array[A] is Seq[A]
  var _size: USize = 0
  var _alloc: USize = 0
  var _ptr: Pointer[A] = Pointer[A]
  new create(len: USize = 0) => true
  fun ref push(value: A) => true
  fun apply(index: USize): this->A ? => error
  fun values(): Iterator[this->A]^ =>
    ArrayValues[this->A]
interface Iterator[A]
  fun ref has_next(): Bool
  fun ref next(): A ?
primitive DoNotOptimise
  fun apply[A](obj: A) => compile_intrinsic
struct NullablePointer[A]
  new create(that: A) => compile_intrinsic
struct RuntimeOptions
