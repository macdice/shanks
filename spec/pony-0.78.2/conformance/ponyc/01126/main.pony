class Foo
  var create: U32
  fun f() =>
    ifdef windows then
      ifdef linux then
        3
      end
    end