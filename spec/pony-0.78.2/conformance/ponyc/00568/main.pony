class Foo2c
  fun test(q: Bool): I16 => 
    match q
    | true => 1
    | false => 7
    else
      11
    end
