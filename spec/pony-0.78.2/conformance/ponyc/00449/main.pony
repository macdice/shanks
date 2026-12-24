class val Foo
class val Bar
type FooBar is (Foo | Bar)
primitive Helper
  fun test[J: FooBar val](): J ? =>
    iftype J <: Foo val then return recover Foo end
    elseif J <: Bar val then return recover Bar end
    end
    error
actor Main
  new create(env: Env) =>
    try Helper.test[Foo]()? end