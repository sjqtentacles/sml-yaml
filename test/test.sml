(* test.sml — structural tests for sml-yaml on top of the Harness. *)
structure Tests =
struct
  open Harness

  structure Y = Yaml

  (* Structural equality on Yaml.t, with epsilon comparison for floats so that
     parse/serialize round-trips don't fail on tiny representation drift. *)
  fun feq (a, b) =
    Real.== (a, b) orelse
    (let val d = Real.abs (a - b)
         val m = Real.max (Real.abs a, Real.abs b)
     in d <= 1e~9 orelse d <= m * 1e~9 end)

  fun eq (Y.Null, Y.Null) = true
    | eq (Y.Bool a, Y.Bool b) = a = b
    | eq (Y.Int a, Y.Int b) = a = b
    | eq (Y.Float a, Y.Float b) = feq (a, b)
    | eq (Y.Str a, Y.Str b) = a = b
    | eq (Y.Seq a, Y.Seq b) = eqList (a, b)
    | eq (Y.Map a, Y.Map b) = eqMap (a, b)
    | eq _ = false
  and eqList ([], []) = true
    | eqList (x :: xs, y :: ys) = eq (x, y) andalso eqList (xs, ys)
    | eqList _ = false
  and eqMap ([], []) = true
    | eqMap ((k1, v1) :: xs, (k2, v2) :: ys) =
        k1 = k2 andalso eq (v1, v2) andalso eqMap (xs, ys)
    | eqMap _ = false

  fun toDebugString v =
    case v of
      Y.Null => "Null"
    | Y.Bool b => "Bool " ^ Bool.toString b
    | Y.Int i => "Int " ^ IntInf.toString i
    | Y.Float r => "Float " ^ Real.toString r
    | Y.Str s => "Str \"" ^ s ^ "\""
    | Y.Seq xs => "Seq [" ^ String.concatWith ", " (List.map toDebugString xs) ^ "]"
    | Y.Map kvs =>
        "Map [" ^ String.concatWith ", "
          (List.map (fn (k, v) => "(\"" ^ k ^ "\", " ^ toDebugString v ^ ")") kvs)
          ^ "]"

  (* The Harness only exports `check`, so encode pass/fail in terms of it,
     folding any detail into the test name for readable failure output. *)
  fun pass name = Harness.check name true
  fun fail name detail =
    Harness.check (name ^ (if detail = "" then "" else ": " ^ detail)) false

  (* check that `parse input` yields a value structurally equal to `expected`. *)
  fun checkParse name (input, expected) =
    (let val actual = Y.parse input
     in if eq (actual, expected) then pass name
        else fail name (toDebugString expected ^ " <> " ^ toDebugString actual)
     end)
    handle e => fail name ("raised " ^ exnMessage e)

  fun checkVal name (actual, expected) =
    if eq (actual, expected) then pass name
    else fail name (toDebugString expected ^ " <> " ^ toDebugString actual)

  fun run () =
    let
      (* 1. scalars *)
      val () = section "scalars"
      val () = checkParse "null" ("null", Y.Null)
      val () = checkParse "tilde-null" ("~", Y.Null)
      val () = checkParse "true" ("true", Y.Bool true)
      val () = checkParse "false" ("false", Y.Bool false)
      val () = checkParse "int" ("42", Y.Int 42)
      val () = checkParse "neg-int" ("-7", Y.Int (~7))
      val () = checkParse "float" ("3.14", Y.Float 3.14)
      val () = checkParse "plain-string" ("hello", Y.Str "hello")
      val () = checkParse "double-quoted" ("\"quoted\"", Y.Str "quoted")
      val () = checkParse "single-quoted" ("'single'", Y.Str "single")
      val () = checkParse "dq-escape" ("\"a\\nb\"", Y.Str "a\nb")
      val () = checkParse "multiword-plain" ("hello world", Y.Str "hello world")

      (* 2. block mappings *)
      val () = section "block mappings"
      val () = checkParse "simple-map"
                 ("name: Alice\nage: 30",
                  Y.Map [("name", Y.Str "Alice"), ("age", Y.Int 30)])
      val () = checkParse "map-quoted-val"
                 ("greeting: \"hi there\"",
                  Y.Map [("greeting", Y.Str "hi there")])
      val () = checkParse "map-null-val"
                 ("a:\nb: 2",
                  Y.Map [("a", Y.Null), ("b", Y.Int 2)])

      (* 3. block sequences *)
      val () = section "block sequences"
      val () = checkParse "simple-seq"
                 ("- a\n- b\n- c", Y.Seq [Y.Str "a", Y.Str "b", Y.Str "c"])
      val () = checkParse "int-seq"
                 ("- 1\n- 2\n- 3", Y.Seq [Y.Int 1, Y.Int 2, Y.Int 3])

      (* 4. nested block *)
      val () = section "nested block"
      val () = checkParse "nested"
                 ("person:\n  name: Bob\n  scores:\n    - 1\n    - 2",
                  Y.Map [("person",
                    Y.Map [("name", Y.Str "Bob"),
                           ("scores", Y.Seq [Y.Int 1, Y.Int 2])])])
      val () = checkParse "seq-of-maps"
                 ("- name: a\n  v: 1\n- name: b\n  v: 2",
                  Y.Seq [Y.Map [("name", Y.Str "a"), ("v", Y.Int 1)],
                         Y.Map [("name", Y.Str "b"), ("v", Y.Int 2)]])

      (* 5. flow + comments + multi-doc *)
      val () = section "flow / comments / multi-doc"
      val () = checkParse "flow-map-seq"
                 ("{a: 1, b: [2, 3]}",
                  Y.Map [("a", Y.Int 1), ("b", Y.Seq [Y.Int 2, Y.Int 3])])
      val () = checkParse "flow-seq"
                 ("[1, 2, 3]", Y.Seq [Y.Int 1, Y.Int 2, Y.Int 3])
      val () = checkParse "flow-nested"
                 ("[[1, 2], [3]]",
                  Y.Seq [Y.Seq [Y.Int 1, Y.Int 2], Y.Seq [Y.Int 3]])
      val () = checkParse "empty-flow-seq" ("[]", Y.Seq [])
      val () = checkParse "empty-flow-map" ("{}", Y.Map [])
      val () = checkParse "comment-trailing"
                 ("x: 1 # comment", Y.Map [("x", Y.Int 1)])
      val () = checkParse "comment-full-line"
                 ("# just a comment\ny: 2", Y.Map [("y", Y.Int 2)])
      val () = checkInt "multi-doc-count"
                 (2, List.length (Y.parseAll "---\na: 1\n---\nb: 2"))
      val () = checkInt "multi-doc-leading"
                 (2, List.length (Y.parseAll "a: 1\n---\nb: 2"))
      val () =
        let val docs = Y.parseAll "---\na: 1\n---\nb: 2"
        in checkVal "multi-doc-first" (hd docs, Y.Map [("a", Y.Int 1)]);
           checkVal "multi-doc-second" (hd (tl docs), Y.Map [("b", Y.Int 2)])
        end

      (* 6. roundtrip + errors *)
      val () = section "roundtrip / errors"
      fun roundtrip name v =
        let val s = Y.toString v
            val v2 = Y.parse s
        in if eq (v, v2) then pass name
           else fail name (toDebugString v ^ " ~> " ^ s ^ " ~> " ^ toDebugString v2)
        end handle e => fail name ("raised " ^ exnMessage e ^ " on [" ^ Y.toString v ^ "]")
      val () = roundtrip "rt-null" Y.Null
      val () = roundtrip "rt-bool" (Y.Bool true)
      val () = roundtrip "rt-int" (Y.Int 12345)
      val () = roundtrip "rt-float" (Y.Float 3.14)
      val () = roundtrip "rt-str" (Y.Str "hello world")
      val () = roundtrip "rt-seq" (Y.Seq [Y.Int 1, Y.Str "a", Y.Bool false])
      val () = roundtrip "rt-map"
                 (Y.Map [("name", Y.Str "Alice"), ("age", Y.Int 30),
                         ("active", Y.Bool true)])
      val () = roundtrip "rt-nested"
                 (Y.Map [("person",
                    Y.Map [("name", Y.Str "Bob"),
                           ("scores", Y.Seq [Y.Int 1, Y.Int 2])])])
      val () = roundtrip "rt-empty-seq" (Y.Seq [])
      val () = roundtrip "rt-empty-map" (Y.Map [])
      val () = checkParse "empty-flow-val" ("{a: }", Y.Map [("a", Y.Null)])
      val () = checkRaises "err-unterminated-dq" (fn () => Y.parse "\"oops")
      val () = checkRaises "err-unterminated-sq" (fn () => Y.parse "'oops")
      val () = checkRaises "err-unterminated-flow-seq" (fn () => Y.parse "[1, 2")
      val () = checkRaises "err-unterminated-flow-map" (fn () => Y.parse "{a: 1")

      (* 7. toStringIndent *)
      val () = section "toStringIndent"
      val nested =
        Y.Map [("person",
          Y.Map [("name", Y.Str "Bob"),
                 ("scores", Y.Seq [Y.Int 1, Y.Int 2])])]
      val () = checkString "indent 2 == toString"
                 (Y.toString nested, Y.toStringIndent 2 nested)
      val () = checkString "indent 4 layout"
                 ("person:\n    name: Bob\n    scores:\n        - 1\n        - 2\n",
                  Y.toStringIndent 4 nested)
      val () =
        let val v2 = Y.parse (Y.toStringIndent 4 nested)
        in checkVal "indent 4 re-parses" (v2, nested) end

      (* 8. JSON bridge *)
      val () = section "json bridge"
      (* scalar typing carried over verbatim (json holds a real, so it is not
         an equality type: compare via constructor tag + jsonToString). *)
      fun jtag j =
        case j of
          Y.JNull => "null" | Y.JBool _ => "bool" | Y.JInt _ => "int"
        | Y.JFloat _ => "float" | Y.JStr _ => "str"
        | Y.JArr _ => "arr" | Y.JObj _ => "obj"
      val () = checkString "type true"  ("bool", jtag (Y.toJson (Y.Bool true)))
      val () = checkString "type false" ("bool", jtag (Y.toJson (Y.Bool false)))
      val () = checkString "type null"  ("null", jtag (Y.toJson Y.Null))
      val () = checkString "type int"   ("int", jtag (Y.toJson (Y.Int 123)))
      val () = checkString "type float" ("float", jtag (Y.toJson (Y.Float 1.5)))
      val () = checkString "type str"   ("str", jtag (Y.toJson (Y.Str "str")))
      val () = checkString "json true"  ("true", Y.jsonToString (Y.toJson (Y.Bool true)))
      val () = checkString "json false" ("false", Y.jsonToString (Y.toJson (Y.Bool false)))
      val () = checkString "json null"  ("null", Y.jsonToString (Y.toJson Y.Null))
      val () = checkString "json int"   ("123", Y.jsonToString (Y.toJson (Y.Int 123)))
      val () = checkString "json float" ("1.5", Y.jsonToString (Y.toJson (Y.Float 1.5)))
      val () = checkString "json str"   ("\"str\"", Y.jsonToString (Y.toJson (Y.Str "str")))
      (* a known small YAML maps to a known JSON string (no floats: exact bytes) *)
      val doc = Y.parse "name: Alice\nage: 30\nactive: true\ntags:\n  - x\n  - y\nnote: ~"
      val () = checkString "yaml -> json string"
                 ("{\"name\":\"Alice\",\"age\":30,\"active\":true,\"tags\":[\"x\",\"y\"],\"note\":null}",
                  Y.toJsonString doc)
      val () = checkString "negative int json" ("-7", Y.toJsonString (Y.Int (~7)))
      val () = checkString "json string escapes" ("\"a\\nb\"", Y.toJsonString (Y.Str "a\nb"))
      (* round-trip a representative doc YAML -> JSON -> YAML preserving structure *)
      val rep =
        Y.Map [("n", Y.Int 1), ("f", Y.Float 1.5), ("b", Y.Bool false),
               ("z", Y.Null), ("s", Y.Str "hi"),
               ("arr", Y.Seq [Y.Int 1, Y.Str "two", Y.Bool true]),
               ("obj", Y.Map [("k", Y.Str "v")])]
      val () = checkVal "fromJson o toJson = id" (Y.fromJson (Y.toJson rep), rep)

      (* 9. large integers (lossless, arbitrary precision) *)
      val () = section "large integers"
      (* YAML integers are unbounded; `Yaml.Int` carries an `IntInf.int` so any
         magnitude parses to its exact value and round-trips identically under
         MLton (fixed-width default `int`) and Poly/ML (fixed-width 63-bit
         default `int`) -- both fixed-width, whereas `IntInf.int` is arbitrary
         on both. A naive machine `int` would overflow past ~2^31 under MLton. *)
      (* > 2^31 (2147483648): exceeds MLton's default 32-bit int range. *)
      val big32 : IntInf.int = 1700000000000
      val () = checkParse "parse int > 2^31" ("1700000000000", Y.Int big32)
      (* a 30-digit integer: far past any fixed-width int on either compiler. *)
      val big30 : IntInf.int = valOf (IntInf.fromString "123456789012345678901234567890")
      val () = checkParse "parse 30-digit int"
                 ("123456789012345678901234567890", Y.Int big30)
      (* negative large integer parses losslessly too. *)
      val () = checkParse "parse negative large int"
                 ("-98765432109876543210", Y.Int (~ (valOf (IntInf.fromString "98765432109876543210"))))
      (* exact value is preserved (not merely a same-tag Int). *)
      val () =
        (case Y.parse "1700000000000" of
           Y.Int i => checkString "large int exact value"
                        ("1700000000000", IntInf.toString i)
         | other => fail "large int exact value"
                      ("expected Int, got " ^ toDebugString other))
      (* YAML -> JSON emits the full magnitude, no overflow / truncation. *)
      val () = checkString "large int to json"
                 ("123456789012345678901234567890",
                  Y.toJsonString (Y.Int big30))
      val () = checkString "large negative int to json"
                 ("-98765432109876543210",
                  Y.toJsonString (Y.Int (~ (valOf (IntInf.fromString "98765432109876543210")))))
      (* YAML text -> parse -> JSON string carries the exact digits through. *)
      val () = checkString "large int yaml-text to json"
                 ("{\"id\":1700000000000}",
                  Y.toJsonString (Y.parse "id: 1700000000000"))
      (* full bridge round-trip YAML.t -> json -> YAML.t is the identity and
         does not crash on an arbitrary-precision magnitude. *)
      val bigDoc =
        Y.Map [("id", Y.Int big32),
               ("huge", Y.Int big30),
               ("nums", Y.Seq [Y.Int big32, Y.Int (~ big30)])]
      val () = checkVal "large int bridge round-trip"
                 (Y.fromJson (Y.toJson bigDoc), bigDoc)
      (* YAML-text -> parse -> toString -> re-parse preserves the exact value. *)
      val () =
        let val v = Y.parse "big: 123456789012345678901234567890"
            val v2 = Y.parse (Y.toString v)
        in checkVal "large int serialize round-trip"
             (v2, Y.Map [("big", Y.Int big30)])
        end

      (* parse must reject the input with a `Fail` parse error *)
      fun rejects name input =
        (ignore (Y.parse input); fail name "expected a parse error")
        handle Fail _ => pass name
             | e => fail name ("raised " ^ exnName e)

      (* 10. plain scalars resolve only on a full match *)
      val () = section "float forms"
      val () = checkParse "version string" ("version: 1.2.3", Y.Map [("version", Y.Str "1.2.3")])
      val () = checkParse "ip address" ("ip: 192.168.1.1", Y.Map [("ip", Y.Str "192.168.1.1")])
      val () = checkParse "missing exponent" ("1e", Y.Str "1e")
      val () = checkParse "trailing dot after fraction" ("1.5.", Y.Str "1.5.")
      val () = checkParse "sign inside" ("1+2.0", Y.Str "1+2.0")
      val () = checkParse "lone dot" (".", Y.Str ".")
      val () = checkParse "dot, no fraction" ("1.", Y.Float 1.0)
      val () = checkParse "dot, no fraction, exponent" ("1.e5", Y.Float 100000.0)
      val () = checkParse "leading dot" ("-.5e-3", Y.Float ~0.0005)
      val () = checkParse "plus sign" ("+1.5E+2", Y.Float 150.0)
      val () = checkParse "infinity" ("[.inf, -.INF, +.Inf]",
                 Y.Seq [Y.Float Real.posInf, Y.Float Real.negInf, Y.Float Real.posInf])
      val () = check "nan" (case Y.parse ".nan" of Y.Float r => Real.isNan r | _ => false)
      val () = checkParse "exponent past int range"
                 ("[1e99999999999, -1e99999999999, 1e-99999999999, 0e99999999999]",
                  Y.Seq [Y.Float Real.posInf, Y.Float Real.negInf, Y.Float 0.0, Y.Float 0.0])

      (* 11. sequences at the parent key's indent, and nested inline items *)
      val () = section "sequence layout"
      val () = checkParse "seq at key indent"
                 ("key:\n- a\n- b", Y.Map [("key", Y.Seq [Y.Str "a", Y.Str "b"])])
      val () = checkParse "seq at key indent, then a key"
                 ("k:\n- x: 1\n  y:\n  - 2\nz: 3",
                  Y.Map [("k", Y.Seq [Y.Map [("x", Y.Int 1), ("y", Y.Seq [Y.Int 2])]]),
                         ("z", Y.Int 3)])
      val () = checkParse "seq at key indent inside item"
                 ("- a:\n  - b\n- c", Y.Seq [Y.Map [("a", Y.Seq [Y.Str "b"])], Y.Str "c"])
      val () = rejects "seq after inline value" "k: 1\n- a"
      val () = rejects "seq after deeper block" "k:\n  - a\n- b"
      val () = checkParse "seq in seq" ("- - a", Y.Seq [Y.Seq [Y.Str "a"]])
      val () = checkParse "seq in seq in seq"
                 ("- - - 1\n    - 2\n  - 3",
                  Y.Seq [Y.Seq [Y.Seq [Y.Int 1, Y.Int 2], Y.Int 3]])
      val () = checkParse "empty nested item" ("- -", Y.Seq [Y.Seq [Y.Null]])
      val () = checkParse "wide gap after dash"
                 ("-   key: v\n    k2: w",
                  Y.Seq [Y.Map [("key", Y.Str "v"), ("k2", Y.Str "w")]])

      (* 12. quotes open a region only at the start of a token *)
      val () = section "quotes and comments"
      val () = checkParse "apostrophe before comment"
                 ("msg: don't # note", Y.Map [("msg", Y.Str "don't")])
      val () = checkParse "apostrophe in key"
                 ("it's: 1\nb: 2", Y.Map [("it's", Y.Int 1), ("b", Y.Int 2)])
      val () = checkParse "escaped quote before #"
                 ("k: \"a \\\" # b\" # c", Y.Map [("k", Y.Str "a \" # b")])
      val () = checkParse "doubled quote before #"
                 ("'it''s # x': 1", Y.Map [("it's # x", Y.Int 1)])
      val () = checkParse "quoted item with #" ("- 'a # b' # c", Y.Seq [Y.Str "a # b"])
      val () = checkParse "quotes in flow"
                 ("k: ['a # b', it's, {\"c\":\"d # e\", f: 'g, h'}] # i",
                  Y.Map [("k", Y.Seq [Y.Str "a # b", Y.Str "it's",
                    Y.Map [("c", Y.Str "d # e"), ("f", Y.Str "g, h")]])])
      val () = checkParse "bracket in plain key" ("a[: 1", Y.Map [("a[", Y.Int 1)])
      val () = checkParse "# without space" ("k: a#b", Y.Map [("k", Y.Str "a#b")])

      (* 13. double-quoted escapes *)
      val () = section "escapes"
      val () = checkParse "\\x" ("\"\\x41\\xe9\"", Y.Str "A\195\169")
      val () = checkParse "\\u" ("\"\\u00e9\\u20AC\"", Y.Str "\195\169\226\130\172")
      val () = checkParse "\\U" ("\"\\U0001F600\"", Y.Str "\240\159\152\128")
      val () = checkParse "surrogate pair" ("\"\\ud83d\\ude00\"", Y.Str "\240\159\152\128")
      val () = checkParse "single-letter escapes"
                 ("\"\\a\\b\\e\\f\\v\\0\\/\\ \\_\\N\\L\\P\"",
                  Y.Str "\a\b\027\f\v\000/ \194\160\194\133\226\128\168\226\128\169")
      val () = rejects "unknown escape" "\"\\q\""
      val () = rejects "truncated \\x" "\"\\x4\""
      val () = rejects "bad hex digit" "\"\\u00g0\""
      val () = rejects "lone high surrogate" "\"\\ud83d\""
      val () = rejects "high surrogate, no low" "\"\\ud83d\\u0041\""
      val () = rejects "lone low surrogate" "\"\\ude00\""
      val () = rejects "past U+10FFFF" "\"\\U00110000\""
      val () = rejects "eight F digits" "\"\\UFFFFFFFF\""

      (* 14. unsupported syntax is an error, not a string *)
      val () = section "unsupported syntax"
      val () = List.app (fn s => rejects ("rejects " ^ String.toString s) s)
                 ["a: &x 1", "b: *x", "a: !!str 1", "a: |", "a: >", "[*x]", "&k a: 1",
                  "? a", "? a: 1", "[a]: 1", "{{a: 1}: 2}", "%YAML 1.2"]
      val () = checkRaises "directive in stream" (fn () => Y.parseAll "%YAML 1.2\n---\na: 1")
      val () = checkParse "indicators inside text"
                 ("[5 * 3, a & b, x!, 50%, ?x, '*y']",
                  Y.Seq (List.map Y.Str ["5 * 3", "a & b", "x!", "50%", "?x", "*y"]))

      (* 15. flow keys and single pairs *)
      val () = section "flow keys"
      val () = checkParse "key without value"
                 ("{a, b: 1, c}", Y.Map [("a", Y.Null), ("b", Y.Int 1), ("c", Y.Null)])
      val () = checkParse "comma in quoted key" ("{\"a, b\": 1}", Y.Map [("a, b", Y.Int 1)])
      val () = checkParse "empty values in a flow mapping"
                 ("{a:, 'b' : , c: 1, d:}",
                  Y.Map [("a", Y.Null), ("b", Y.Null), ("c", Y.Int 1), ("d", Y.Null)])
      val () = checkParse "nested empty flow value"
                 ("k: [{a: }, 1]",
                  Y.Map [("k", Y.Seq [Y.Map [("a", Y.Null)], Y.Int 1])])
      val () = checkRaises "missing flow mapping entry" (fn () => Y.parse "{a: , , b}")
      val () = checkRaises "missing flow sequence entry" (fn () => Y.parse "[a, , b]")
      val () = checkRaises "flow value cut short" (fn () => Y.parse "{a: ")
      val () = checkParse "? directly before a colon is a plain key"
                 ("?: a\nb: {?: 1}",
                  Y.Map [("?", Y.Str "a"), ("b", Y.Map [("?", Y.Int 1)])])
      val () = checkRaises "? then a space is a complex key" (fn () => Y.parse "? : a")
      val () = checkRaises "? alone in a flow mapping" (fn () => Y.parse "{?}")
      val () = checkParse "single pair" ("[a: 1]", Y.Seq [Y.Map [("a", Y.Int 1)]])
      val () = checkParse "pairs among values"
                 ("[x, a: [b: 1], \"c\":2, d: ]",
                  Y.Seq [Y.Str "x", Y.Map [("a", Y.Seq [Y.Map [("b", Y.Int 1)]])],
                         Y.Map [("c", Y.Int 2)], Y.Map [("d", Y.Null)]])
      val () = checkParse "colon inside flow text"
                 ("[http://x.y, 10:30]", Y.Seq [Y.Str "http://x.y", Y.Str "10:30"])

      (* 16. tabs, duplicate keys, document markers *)
      val () = section "tabs / duplicate keys / markers"
      val () = rejects "tab indentation" "a:\n\tb: 1"
      val () = rejects "tab after spaces" "a:\n  \tb: 1"
      val () = checkParse "tabs elsewhere"
                 ("a:\t1\n\t\n\t# note\nb: 2", Y.Map [("a", Y.Int 1), ("b", Y.Int 2)])
      val () = checkParse "tab before a lone value" ("\t[1]", Y.Seq [Y.Int 1])
      val () = rejects "duplicate block key" "a: 1\nb: 2\n\"a\": 3"
      val () = rejects "duplicate flow key" "{b: 1, c: 2, a: 3, b: 4}"
      val () = checkParse "same key at two levels"
                 ("a: 1\nb:\n  a: 2", Y.Map [("a", Y.Int 1), ("b", Y.Map [("a", Y.Int 2)])])
      fun checkAll name (input, expected) =
        checkVal name (Y.Seq (Y.parseAll input), Y.Seq expected)
        handle e => fail name ("raised " ^ exnMessage e)
      val a1 = Y.Map [("a", Y.Int 1)]
      val () = checkAll "empty document" ("---\n\n---\na: 1", [Y.Null, a1])
      val () = checkAll "empty document, more blanks" ("---\n\n\n---\na: 1", [Y.Null, a1])
      val () = checkAll "comment before marker" ("# c\n\n---\na: 1", [a1])
      val () = checkAll "marker at end" ("a: 1\n---\n", [a1, Y.Null])
      val () = checkAll "empty stream" ("", [Y.Null])

      (* 17. serializer: exact text, and values that must read back *)
      val () = section "serializer"
      fun text name (expected, v) = (checkString name (expected, Y.toString v); roundtrip name v)
      val () = text "negative int" ("-5", Y.Int ~5)
      val () = text "integral float" ("1.0", Y.Float 1.0)
      val () = text "negative float" ("-0.001", Y.Float ~0.001)
      val () = text "17 digits" ("0.30000000000000004", Y.Float (0.1 + 0.2))
      val () = text "small float" ("1e-300", Y.Float 1E~300)
      val () = text "small float, 17 digits" ("1.2345678901234567e-8", Y.Float 1.2345678901234567E~8)
      val () = text "+inf" (".inf", Y.Float Real.posInf)
      val () = text "-inf" ("-.inf", Y.Float Real.negInf)
      val () = checkString "nan text" (".nan", Y.toString (Y.Float (Real.posInf - Real.posInf)))
      val () = roundtrip "rt 1e300" (Y.Float 1E300)
      val () = check "tiny float reads back exactly"
                 (case Y.parse (Y.toString (Y.Float 1.2345678901234567E~30)) of
                    Y.Float r => Real.== (r, 1.2345678901234567E~30) | _ => false)
      val () = checkString "json 17 digits" ("0.30000000000000004", Y.toJsonString (Y.Float (0.1 + 0.2)))
      val () = checkString "json small float" ("-1e-30", Y.toJsonString (Y.Float ~1E~30))
      val () = checkString "json non-finite" ("[null,null]",
                 Y.toJsonString (Y.Seq [Y.Float Real.posInf, Y.Float (Real.posInf - Real.posInf)]))
      val () = List.app
                 (fn s => text ("quotes " ^ String.toString s) ("\"" ^ s ^ "\"", Y.Str s))
                 ["True", "TRUE", "False", "FALSE", "Null", "NULL", "&x", "*x", "!x", "%x",
                  "@x", "`x", "|", ">", "? x", "?", "---", "...", ".inf", ".nan", "0x1F",
                  "0o17", "- a"]
      val () = text "plain version string" ("1.2.3", Y.Str "1.2.3")
      val () = text "carriage return" ("\"1\\r\"", Y.Str "1\r")
      val () = text "control characters" ("\"a\\x01\\x7F\"", Y.Str "a\001\127")
      val () = roundtrip "rt quote and #" (Y.Str "a\" # b")
      val () = roundtrip "rt quote in key" (Y.Map [("a\"b", Y.Int 1), ("c'd: e", Y.Str "\\")])
      val () = List.app
                 (fn n => checkRaises ("indent step " ^ Int.toString n)
                            (fn () => Y.toStringIndent n nested))
                 [0, ~1]
      val () = checkVal "indent step 1 re-parses" (Y.parse (Y.toStringIndent 1 nested), nested)
      (* Poly/ML 5.9.2 reads these decimals as half their value. *)
      val () = text "2^63" ("9223372036854775808.0", Y.Float (Math.pow (2.0, 63.0)))
      val () = text "2^-52" ("2.220446049250313e-16", Y.Float (Math.pow (2.0, ~52.0)))
      val () = check "reads 2.220446049250313e-16 exactly"
                 (case Y.parse "2.220446049250313e-16" of
                    Y.Float r => Real.== (r, Math.pow (2.0, ~52.0)) | _ => false)
    in
      Harness.run ()
    end
end
