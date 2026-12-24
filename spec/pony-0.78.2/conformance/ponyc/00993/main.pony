class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref dostuff() ? =>
c = (consume c; consume c)
error