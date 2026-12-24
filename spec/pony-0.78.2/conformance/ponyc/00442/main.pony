class LitString
interface AST
interface HasDocs
  fun val docs(): (LitString, LitString)
actor Main
  new create(env: Env) => None
  fun foo[A: AST val](node: A) =>
    try
      iftype A <: HasDocs val
      then node.docs()
      end as (LitString, LitString)
    end