class iso C
actor Main
new create(env: Env) =>
var c = C
try
  c = if true then error else consume c end
end