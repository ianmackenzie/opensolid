# opensolid

## Reading STEP files

`OpenSolid.Step.parse` takes the text of a Part 21 file and returns either a
parse error with a source location or a header and a map keyed by instance ID.
For example, `#8=LINE('',#3,#5);` gives the following entry at key `8`.

```haskell
Step.Simple (Step.Record "LINE" [Step.StringValue "", Step.Reference 3, Step.Reference 5])
```

The parser in `src/OpenSolid/Step/Parse.hs` handles the three standard header
records and one unnamed DATA section. It reads UTF-8 text with doubled quotes
and backslashes as emitted by `Step.builder`. It leaves enumeration values
and references for the caller to interpret, so even cyclic references can
be inspected without building geometry.
