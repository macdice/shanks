class LitString
interface AST
interface HasText
interface HasDocs is HasText
  fun val docs(): (LitString | None)
actor Main
  new create(env: Env) => None
  fun foo[A: AST val](node: A) =>
    try
      iftype A <: HasText val then
        iftype A <: HasDocs val
        then node.docs()
        end
      end as LitString
    end