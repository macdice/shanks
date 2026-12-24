trait Concrete
fun hello(x: U32): U32 =>
let f = {()(x): U32 => x }
f()
trait Abstract1
fun hello(x: U32): U32
actor Main is (Abstract1 & Concrete)
new create(env: Env) =>
hello(42)