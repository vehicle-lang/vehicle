module SemanticTokens.Declarations where

import Language.LSP.Protocol.Types (SemanticTokenTypes (..))
import SemanticTokens.Common (OverlapMode (..), as, expectTokens)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

test_tokensDeclarations :: TestTree
test_tokensDeclarations =
  testGroup "declarations" $
    [ testCase "single-argument function" $
        expectTokens
          [ "foo" `as` (SemanticTokenTypes_Function, []),
            " ",
            ":" `as` (SemanticTokenTypes_Operator, []),
            " ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            " ",
            "->" `as` (SemanticTokenTypes_Operator, []),
            " ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            "\n",
            "foo" `as` (SemanticTokenTypes_Function, []),
            " ",
            "x" `as` (SemanticTokenTypes_Variable, []),
            " = ",
            "x" `as` (SemanticTokenTypes_Variable, []),
            "\n"
          ]
          NoOverlaps,
      testCase "blocks" $
        expectTokens
          [ "parameter" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "p" `as` (SemanticTokenTypes_Variable, []),
            ":\n  ",
            "type" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "Nat" `as` (SemanticTokenTypes_Type, []),
            "\n  ",
            "inferable" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "True" `as` (SemanticTokenTypes_Keyword, []),
            "\n"
          ]
          NoOverlaps,
      testCase "networks with a single input and output" $
        expectTokens
          [ "network" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "f" `as` (SemanticTokenTypes_Function, []),
            ":\n",
            "  ",
            "input" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "x" `as` (SemanticTokenTypes_Variable, []),
            ":\n    ",
            "type" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            "\n",
            "  ",
            "output" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "y" `as` (SemanticTokenTypes_Variable, []),
            ":\n    ",
            "type" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            "\n"
          ]
          NoOverlaps,
      testCase "networks with several inputs" $
        expectTokens
          [ "network" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "f" `as` (SemanticTokenTypes_Function, []),
            ":\n",
            "  ",
            "input" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "a" `as` (SemanticTokenTypes_Method, []),
            ":\n    ",
            "type" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            "\n",
            "  ",
            "input" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "b" `as` (SemanticTokenTypes_Method, []),
            ":\n    ",
            "type" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            "\n",
            "  ",
            "output" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "y" `as` (SemanticTokenTypes_Variable, []),
            ":\n    ",
            "type" `as` (SemanticTokenTypes_Property, []),
            " = ",
            "Real" `as` (SemanticTokenTypes_Type, []),
            "\n"
          ]
          AllowStrictOverlaps,
      testCase "type aliases" $
        expectTokens
          [ "type" `as` (SemanticTokenTypes_Keyword, []),
            " ",
            "Alias" `as` (SemanticTokenTypes_Type, []),
            " = ",
            "Nat" `as` (SemanticTokenTypes_Type, []),
            "\n"
          ]
          NoOverlaps
    ]
