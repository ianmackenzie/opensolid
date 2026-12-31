module Tests.Step (tests) where

import OpenSolid.Binary qualified as Binary
import OpenSolid.Map qualified as Map
import OpenSolid.Prelude
import OpenSolid.Step qualified as Step
import OpenSolid.Step.Header qualified as Header
import OpenSolid.Text qualified as Text
import Test (Test)
import Test qualified

tests :: List Test
tests =
  [ roundTrip
  , references
  , Test.verify "Empty DATA section" do
      case Step.parse (file "") of
        Err message -> Test.fail message
        Ok (_, entities) -> Test.expect (Map.isEmpty entities)
  , invalid "Duplicate ID" (file "#1=A();#1=B();")
  , invalid "Missing parameter" (file "#2=A(1,);")
  , invalid "Missing exponent" (file "#2=A(1.E+);")
  , invalid "Unterminated string" (file "#2=A('abc);")
  , invalid "Unterminated comment" (file "/*")
  , invalid "Invalid binary prefix" (file "#2=A(\"4FF\");")
  , invalid "Empty complex entity" (file "#2=();")
  , invalid "Overflowing ID" (file "#18446744073709551617=A();")
  , invalid "Missing header" "ISO-10303-21;DATA;ENDSEC;END-ISO-10303-21;"
  , invalid "Trailing input" (file "" <> "extra")
  ]

roundTrip :: Test
roundTrip = Test.verify "Parse Step.builder output" do
  let header =
        Step.header
          ( "description" ::: ["A test"]
          , "implementationLevel" ::: "2;1"
          , "fileName" ::: "O'Brien\\test.stp"
          , "timestamp" ::: "2026-01-01T00:00:00"
          , "author" ::: ["A", "B"]
          , "organization" ::: ["Example"]
          , "preprocessorVersion" ::: "1"
          , "originatingSystem" ::: "OpenSolid"
          , "authorization" ::: ""
          , "schemaIdentifiers" ::: ["TEST"]
          )
  let point = Step.entity "point" [Step.text "a'b\\c", Step.list Step.number [1.0, -2.5]]
  let line = Step.entity "line" [Step.referenceTo point, Step.bool True, Step.enum "red"]
  let input = Text.assumeUtf8 (Binary.bytes (Step.builder header [line]))
  case Step.parse input of
    Err message -> Test.fail message
    Ok (parsed, entities) -> do
      let coordinates = Step.Aggregate [Step.RealValue 1.0, Step.RealValue -2.5]
      let pointRecord = Step.Record "POINT" [Step.StringValue "a'b\\c", coordinates]
      let lineRecord =
            Step.Record "LINE" [Step.Reference 1, Step.Enumeration "T", Step.Enumeration "RED"]
      Test.all
        [ Test.expect (Header.fileName parsed == Header.fileName header)
        , Test.expect (Header.author parsed == ["A", "B"])
        , Test.expect (Header.schemaIdentifiers parsed == ["TEST"])
        , Test.expect $
            Map.toList entities == [(1, Step.Simple pointRecord), (2, Step.Simple lineRecord)]
        ]

file :: Text -> Text
file contents =
  Text.multiline
    [ "ISO-10303-21; HEADER;"
    , "FILE_DESCRIPTION(('Example'),'2;1');"
    , "FILE_NAME('a','b',('c'),('d'),'e','f','');"
    , "FILE_SCHEMA(('TEST')); ENDSEC;"
    , "DATA;"
    , contents
    , "ENDSEC; END-ISO-10303-21;"
    ]

references :: Test
references = Test.verify "Nonconsecutive IDs, complex records and cyclic references" do
  let input = file "#9 = (A(#42,/*,*/$,*) B());\n#42=C(#9,TYPE((+7,-1.E-2)),\"0af\");"
  case Step.parse input of
    Err message -> Test.fail message
    Ok (_, entities) -> do
      let a = Step.Record "A" [Step.Reference 42, Step.Null, Step.Derived]
      let b = Step.Record "B" []
      let typed = Step.Typed "TYPE" (Step.Aggregate [Step.IntegerValue 7, Step.RealValue -0.01])
      let c = Step.Record "C" [Step.Reference 9, typed, Step.BinaryValue "0af"]
      Test.expect (Map.toList entities == [(9, Step.Complex (a :| [b])), (42, Step.Simple c)])

invalid :: Text -> Text -> Test
invalid label input = Test.verify label do
  case Step.parse input of
    Err message -> Test.expect (not (Text.isEmpty message))
    Ok _ -> Test.fail "Expected a parse error"
