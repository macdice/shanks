type Nums is (F64 | I64)
primitive Helper
  fun test[J: Nums val](): J ? =>
    iftype J <: F64 val then return F64(0)
    elseif J <: I64 val then return I64(0)
    end
    error
actor Main
  new create(env: Env) =>
    try Helper.test[F64]()? end