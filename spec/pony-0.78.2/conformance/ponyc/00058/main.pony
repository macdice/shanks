class Foo
var i: USize = 0
fun ref boom() => i = 3
actor Main
new create(env: Env) =>
let a: Foo val = Foo
call_boom[Foo val](a)
fun call_boom[A: Foo #read](x: A) =>
x.boom()