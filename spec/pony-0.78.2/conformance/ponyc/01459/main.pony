class iso C
interface I
fun ref do1(z: C): C iso^ => consume z
class D is I
actor Main
var c: C
var d: I
new create(env: Env) =>
c = C
d = D
try
  dostuff()?
end
fun ref dostuff() ? =>
c = d.do1(consume c)
error