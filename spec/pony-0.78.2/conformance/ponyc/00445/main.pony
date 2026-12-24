type Nums is (F64 | I64)
primitive Helper
  fun test[J: Nums val](): J ? =>
    iftype J <: F64 val then F64(0)
    elseif J <: I64 val then I64(0)
    else error
    end
actor Main
  new create(env: Env) =>
    try Helper.test[F64]()? end