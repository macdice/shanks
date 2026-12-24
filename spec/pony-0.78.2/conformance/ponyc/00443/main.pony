class val Foo
class val Bar
type FooBar is (Foo | Bar)
primitive Helper
  fun test[J: FooBar val](): J ? =>
    iftype J <: Foo val then recover Foo end
    elseif J <: Bar val then recover Bar end
    else error
    end
actor Main
  new create(env: Env) =>
    try Helper.test[Foo]()? end