primitive DoIt[T: (U8 | I8)]
  fun apply(arg: T): T =>
    let do_it = {(v: T): T =>
      iftype T <: U8 then
        v
      else
        v
      end
    }
    do_it(arg)
actor Main
  new create(env: Env) => None