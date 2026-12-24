class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
foo(U32(1))
fun foo(x: (U32 | String val)) =>
let c = C
try
  match x
  | let n: U32 => P() ?
  | let s: String val => let d = consume c
  end
else
  let d = consume c
end