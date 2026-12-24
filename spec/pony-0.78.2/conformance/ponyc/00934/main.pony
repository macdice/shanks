type JsonValue is (String | F64 | Bool | None | JsonArray)
type JsonArray is Array[JsonValue]
actor Main
  new create(env: Env) =>
    None