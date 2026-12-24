class Foo4c
  fun test(q: (U16, F32)): Bool => 
    match q
    | (16, 17) => true
    | (32, 33) => false
    else
      false
    end
