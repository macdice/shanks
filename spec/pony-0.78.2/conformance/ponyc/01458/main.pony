class iso C
trait T
fun ref do1(z: C): C iso^ => consume z
class D is T
actor Main
var c: C
var d: D
new create(env: Env) =>
c = C
d = D
try
  dostuff()?
end
fun ref dostuff() ? =>
c = d.do1(consume c)
error