class LitString
interface AST
interface HasDocs
  fun val docs(): (LitString | None)
actor Main
  new create(env: Env) => None
  fun foo[A: AST val, B: AST val](a: A, b: B) =>
    try
      iftype (A, B) <: (HasDocs val, HasDocs val)
      then a.docs()
      end as LitString
    end