class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref do2() => c
fun ref do1(z: C): C iso^ =>
do2()
consume z
fun ref dostuff() ? =>
c = do1(consume c)
error