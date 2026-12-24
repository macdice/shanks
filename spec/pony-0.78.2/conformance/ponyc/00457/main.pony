type StringOrU32 is (String | U32)
class MyBox[A: StringOrU32]
  new create() => None
  fun clone(): MyBox[A]^ =>
    iftype A <: String val then
      recover iso MyBox[A].create() end
    else
      MyBox[A].create()
    end
actor Main
  new create(env: Env) =>
    let a = MyBox[String val].create()
    a.clone()
