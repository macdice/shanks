interface I
  fun ref f(): I
interface J[A]
  fun ref g(): J[A]
class C is I
  fun ref f(): I => this
class D[A] is J[A]
  fun ref g(): J[A] => this
actor Main
  new create(env: Env) =>
    let c: I = C
    let d: J[U32] = D[U32]