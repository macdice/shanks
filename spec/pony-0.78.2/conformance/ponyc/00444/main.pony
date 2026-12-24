primitive Foo
primitive Bar
type FooBar is (Foo | Bar)
primitive Helper
  fun test[J: FooBar val](): J ? =>
    iftype J <: Foo val then Foo
    elseif J <: Bar val then Bar
    else error
    end
actor Main
  new create(env: Env) =>
    try Helper.test[Foo]()? end