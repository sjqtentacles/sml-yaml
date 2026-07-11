(* demo.sml - parse block/flow YAML, re-serialize with different indent
   widths, bridge to JSON, and split a multi-document stream. Deterministic:
   identical output on every run and both compilers, including Float
   scalars (Yaml.toString formats reals via a shortest-round-trip
   fixed-decimal search, not the Basis Real.toString, so it stays
   byte-identical across MLton and Poly/ML). *)

structure Y = Yaml

val doc =
  Y.parse
    ("name: Alice\nadmin: true\nnote: ~\nscore: 3.5\n"
     ^ "tags:\n  - ml\n  - yaml\n  - parser")

val () = print "Parsed a block mapping with a nested sequence:\n"
val () = print (Y.toString doc)   (* toString already ends in a newline *)

val () = print "\nRe-serialized with a 4-space indent step:\n"
val () = print (Y.toStringIndent 4 doc)

val flowDoc = Y.parse "{a: 1, b: [2, 3], c: {d: 4}}"
val () = print "\nFlow-style input {a: 1, b: [2, 3], c: {d: 4}} re-serialized:\n"
val () = print (Y.toString flowDoc)

val () = print "\nRound trip (parse (toString doc) reprints identically): "
val () =
  print (if Y.toString (Y.parse (Y.toString doc)) = Y.toString doc
         then "OK\n" else "FAIL\n")

val () = print "\nJSON bridge:\n"
val () = print ("  " ^ Y.toJsonString doc ^ "\n")

val () = print "\nMulti-document stream \"---\\na: 1\\n---\\nb: 2\\n---\\nc: 3\":\n"
val docs = Y.parseAll "---\na: 1\n---\nb: 2\n---\nc: 3"
val () = List.app (fn d => print ("  " ^ Y.toString d)) docs
