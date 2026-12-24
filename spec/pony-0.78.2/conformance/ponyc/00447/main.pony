type Nums is (F64 | I64 | U32)
primitive Helper
  fun test[J: Nums val](): J ? =>
    iftype J <: F64 val then F64(1)
    elseif J <: I64 val then I64(2)
    elseif J <: U32 val then U32(3)
    else error
    end
actor Main
  new create(env: Env) =>
    try Helper.test[F64]()? end