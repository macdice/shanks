class MyBox[A]
  new create() => None
  fun clone(): MyBox[A]^ ? =>
    iftype A <: Any val then
      return recover iso MyBox[A].create() end
    end
    error
actor Main
  new create(env: Env) =>
    let a = MyBox[String val].create()
    try a.clone()? end
