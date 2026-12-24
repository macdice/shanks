class val A
class val B
class val C
type ABC is (A | B | C)
primitive Helper
  fun test[J: ABC val](): J ? =>
    iftype J <: A val then recover A end
    elseif J <: B val then recover B end
    elseif J <: C val then recover C end
    else error
    end
actor Main
  new create(env: Env) =>
    try Helper.test[A]()? end