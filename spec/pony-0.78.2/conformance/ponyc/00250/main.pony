interface I1
  fun @foo()
interface I2
  fun bar()
interface I3
  fun foo()
interface I4
  fun @bar()
actor Main
  new create(env: Env) =>
    let t = this
    let o = object ref
      fun foo() => None
      fun @bar() => None
    end
    let i1: I1 = t
    let i2: I2 = t
    let i3: I3 = o
    let i4: I4 = o
  fun @foo() =>
    None
  fun bar() =>
    None