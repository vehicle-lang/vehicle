module Tests
  ( ingredients,
    tests,
  )
where

import Crashes (test_crashes)
import Diagnostics.Editing (test_diagnosticsEditing)
import SemanticTokens.Binders (test_tokensBinders)
import SemanticTokens.Comments (test_tokensComments)
import SemanticTokens.Declarations (test_tokensDeclarations)
import SemanticTokens.EdgeCases (test_tokenEdgeCases)
import SemanticTokens.Simple (test_tokensSimple)
import SemanticTokens.TokenTypes (test_tokenTypes)
import Session.Smoke (test_sessionSmoke)
import Test.Tasty (TestTree, defaultIngredients, testGroup)
import Test.Tasty.Ingredients (Ingredient)

tests :: IO TestTree
tests =
  pure $
    testGroup
      "LSP Tests"
      [ test_sessionSmoke,
        test_diagnosticsEditing,
        test_tokensSimple,
        test_tokensBinders,
        test_tokensComments,
        test_tokensDeclarations,
        test_tokenTypes,
        test_tokenEdgeCases,
        test_crashes
      ]

ingredients :: [Ingredient]
ingredients = defaultIngredients
