class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  c = if true then error else consume c end
end