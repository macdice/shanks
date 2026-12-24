class MyBox[A]
  new create() => None
  fun clone(): MyBox[A]^ =>
    iftype A <: Any val then
      recover iso MyBox[U8].create() end
    else
      MyBox[A].create()
    end
actor Main
  new create(env: Env) =>
    let a = MyBox[String val].create()
    a.clone()
