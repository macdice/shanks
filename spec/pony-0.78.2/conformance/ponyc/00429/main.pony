trait Speak
  fun tag hello(): None
class val Dog is Speak
  fun tag hello(): None => None
actor Main
  new create(env: Env) =>
    let f = {[A](x': A) =>
      iftype A <: Speak then
        None
      else
        x'.hello()
      end}
    f[Dog](Dog)