class MyBox[A]
  new create() => None
  fun clone(): MyBox[A]^ =>
    iftype A <: Any #share then
      recover iso MyBox[A].create() end
    else
      MyBox[A].create()
    end
actor Main
  new create(env: Env) =>
    let a = MyBox[U32].create()
    a.clone()
