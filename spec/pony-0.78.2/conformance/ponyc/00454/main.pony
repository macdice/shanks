trait val Base
class val Foo is Base
class val Bar is Base
type FooBar is (Foo | Bar)
primitive Helper
  fun test[J: FooBar val](): J ? =>
    iftype J <: Base val then
      iftype J <: Foo val then recover Bar end
      else error
      end
    else error
    end
actor Main
  new create(env: Env) =>
    try Helper.test[Foo]()? end