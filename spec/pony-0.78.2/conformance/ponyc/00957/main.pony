type JsonNull    is None
type JsonBoolean is Bool
type JsonString  is String
type JsonNumber  is F64
type JsonArray   is Array[JsonEntity]
type JsonEntity is
  ( JsonNull
  | JsonBoolean
  | JsonString
  | JsonNumber
  | JsonArray)
actor Main
  new create(env: Env) =>
    None