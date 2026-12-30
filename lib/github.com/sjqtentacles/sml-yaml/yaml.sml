structure Yaml :> YAML =
struct
  datatype t
    = Null
    | Bool   of bool
    | Int    of IntInf.int
    | Float  of real
    | Str    of string
    | Seq    of t list
    | Map    of (string * t) list

  fun err msg = raise Fail ("YAML parse error: " ^ msg)

  (* ---- small string helpers ---------------------------------------- *)

  fun isWs c = c = #" " orelse c = #"\t"
  fun isSpace c = isWs c orelse c = #"\n" orelse c = #"\r"

  fun ltrim s =
    Substring.string (Substring.dropl isWs (Substring.full s))
  fun rtrim s =
    Substring.string (Substring.dropr isWs (Substring.full s))
  fun trim s = ltrim (rtrim s)

  (* Index just past the quoted region opening at `i`, or the end of `s` when it
     is never closed. `''` and backslash escapes do not close it. *)
  fun skipQuoted (s, i) =
    let
      val n = String.size s
      val q = String.sub (s, i)
      fun go j =
        if j >= n then n
        else
          let val c = String.sub (s, j) in
            if c = #"\\" andalso q = #"\"" then go (j + 2)
            else if c <> q then go (j + 1)
            else if q = #"'" andalso j + 1 < n andalso String.sub (s, j + 1) = q
              then go (j + 2)
            else j + 1
          end
    in go (i + 1) end

  (* Where the scanner is inside flow collections: in a sequence, in a mapping
     before the `:` of an entry, or in a mapping after it. *)
  datatype flowCtx = InSeq | InKey | InVal

  datatype target = Comment | MapColon

  (* Walk one source line and return the index of the first `#` that starts a
     comment (at the start or after whitespace), or of the first `:` outside
     flow collections that ends a block mapping key. `tok` is true where a key
     or value may start: only there does a quote open a quoted region or a
     bracket open a flow collection, so `don't` and `a[0` are plain text. *)
  fun scanLine target s =
    let
      val n = String.size s
      fun colonAt j = j < n andalso String.sub (s, j) = #":"
      fun wsAt j = j >= n orelse isWs (String.sub (s, j))
      fun go (i, prevWs, tok, ctx) =
        if i >= n then NONE
        else
          let
            val c = String.sub (s, i)
            fun next (tok, ctx) = go (i + 1, false, tok, ctx)
          in
            if isWs c then go (i + 1, true, tok, ctx)
            else if c = #"#" andalso prevWs then
              (case target of Comment => SOME i | MapColon => NONE)
            else if tok andalso (c = #"\"" orelse c = #"'") then
              let val j = skipQuoted (s, i) in
                case ctx of
                  InSeq :: _ => if colonAt j then go (j + 1, false, true, ctx)
                                else go (j, false, false, ctx)
                | _ => go (j, false, false, ctx)
              end
            else
              case ctx of
                [] =>
                  if c = #":" andalso wsAt (i + 1) then
                    (case target of MapColon => SOME i | Comment => next (true, ctx))
                  else if tok andalso c = #"[" then next (true, [InSeq])
                  else if tok andalso c = #"{" then next (true, [InKey])
                  else next (tok andalso c = #"-" andalso wsAt (i + 1), ctx)
              | top :: up =>
                  (case (c, top) of
                     (#"[", _) => next (true, InSeq :: ctx)
                   | (#"{", _) => next (true, InKey :: ctx)
                   | (#"]", _) => next (false, up)
                   | (#"}", _) => next (false, up)
                   | (#",", InVal) => next (true, InKey :: up)
                   | (#",", _) => next (true, ctx)
                   | (#":", InKey) => next (true, InVal :: up)
                   | (#":", InSeq) => next (wsAt (i + 1), ctx)
                   | _ => next (false, ctx))
          end
    in go (0, true, true, []) end

  (* Strip an unquoted trailing `#` comment. *)
  fun stripComment s =
    case scanLine Comment s of
      SOME i => String.substring (s, 0, i)
    | NONE => s

  (* ---- scalar interpretation --------------------------------------- *)

  (* UTF-8 encoding of a code point (0 .. 0x10FFFF). *)
  fun utf8 cp =
    let fun tail k = Char.chr (0x80 + (cp div k) mod 64)
    in
      if cp < 0x80 then String.str (Char.chr cp)
      else if cp < 0x800 then
        String.implode [Char.chr (0xC0 + cp div 64), tail 1]
      else if cp < 0x10000 then
        String.implode [Char.chr (0xE0 + cp div 4096), tail 64, tail 1]
      else
        String.implode [Char.chr (0xF0 + cp div 262144), tail 4096, tail 64, tail 1]
    end

  (* The value of the `len` hex digits at `i`. Stops accumulating above the
     Unicode range so eight digits cannot overflow a 32-bit int. *)
  fun hexAt (s, i, len) =
    if i + len > String.size s then err "truncated escape in double-quoted string"
    else
      let
        fun digit c =
          if Char.isDigit c then Char.ord c - 48
          else if Char.isHexDigit c then Char.ord (Char.toLower c) - 87
          else err "bad hex digit in double-quoted escape"
        fun add (c, acc) =
          let val d = digit c
          in if acc > 0x10FFFF then acc else acc * 16 + d end
      in Substring.foldl add 0 (Substring.substring (s, i, len)) end

  fun parseDoubleQuoted s =
    (* s includes surrounding double quotes *)
    let
      val n = String.size s
      (* `acc` holds string pieces, last first *)
      fun go (i, acc) =
        if i >= n then err "unterminated double-quoted string"
        else
          let val c = String.sub (s, i) in
            if c = #"\"" then (String.concat (List.rev acc), i + 1)
            else if c = #"\\" then
              if i + 1 >= n then err "dangling escape in double-quoted string"
              else
                let
                  val e = String.sub (s, i + 1)
                  fun lit r = go (i + 2, r :: acc)
                in
                  case e of
                    #"n" => lit "\n" | #"t" => lit "\t" | #"r" => lit "\r"
                  | #"\\" => lit "\\" | #"\"" => lit "\"" | #"0" => lit "\000"
                  | #"/" => lit "/" | #" " => lit " " | #"\t" => lit "\t"
                  | #"a" => lit "\a" | #"b" => lit "\b" | #"e" => lit "\027"
                  | #"f" => lit "\f" | #"v" => lit "\v"
                  | #"N" => lit (utf8 0x85) | #"_" => lit (utf8 0xA0)
                  | #"L" => lit (utf8 0x2028) | #"P" => lit (utf8 0x2029)
                  | #"x" => code (i, 2, acc)
                  | #"u" => code (i, 4, acc)
                  | #"U" => code (i, 8, acc)
                  | _ => err ("unknown escape \\" ^ String.str e
                              ^ " in double-quoted string")
                end
            else go (i + 1, String.str c :: acc)
          end
      (* The `len`-digit code point escape whose backslash is at `i`. As in
         JSON, a \u high surrogate must be followed by a \u low one. *)
      and code (i, len, acc) =
        let
          val cp = hexAt (s, i + 2, len)
          val j = i + 2 + len
        in
          if cp > 0x10FFFF then err "escape is not a Unicode code point"
          else if cp < 0xD800 orelse cp > 0xDFFF then go (j, utf8 cp :: acc)
          else if len = 4 andalso cp < 0xDC00 andalso j + 1 < n
                  andalso String.substring (s, j, 2) = "\\u" then
            let val lo = hexAt (s, j + 2, 4) in
              if lo < 0xDC00 orelse lo > 0xDFFF then err "unpaired surrogate escape"
              else go (j + 6, utf8 (0x10000 + (cp - 0xD800) * 1024
                                    + (lo - 0xDC00)) :: acc)
            end
          else err "unpaired surrogate escape"
        end
    in
      if n < 1 orelse String.sub (s, 0) <> #"\"" then err "expected double quote"
      else
        let val (str, next) = go (1, [])
        in if next <> n then err "trailing data after double-quoted string"
           else str
        end
    end

  fun parseSingleQuoted s =
    (* single quotes; '' is an escaped quote *)
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then err "unterminated single-quoted string"
        else
          let val c = String.sub (s, i) in
            if c = #"'" then
              if i + 1 < n andalso String.sub (s, i + 1) = #"'"
              then go (i + 2, #"'" :: acc)
              else (String.implode (List.rev acc), i + 1)
            else go (i + 1, c :: acc)
          end
    in
      if n < 1 orelse String.sub (s, 0) <> #"'" then err "expected single quote"
      else
        let val (str, next) = go (1, [])
        in if next <> n then err "trailing data after single-quoted string"
           else str
        end
    end

  fun looksLikeInt s =
    let val ss = if String.size s > 0 andalso
                    (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"+")
                 then String.extract (s, 1, NONE) else s
    in ss <> "" andalso CharVector.all Char.isDigit ss end

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* The core-schema float form, matched against the whole string:
       [-+]? ( \. [0-9]+ | [0-9]+ ( \. [0-9]* )? ) ( [eE] [-+]? [0-9]+ )?
     The digits are handed to `Real.fromString` in the one shape it reads
     completely, with the exponent capped where every result is already 0 or
     infinite, so an exponent beyond the `int` range cannot raise. *)
  fun floatOfString s =
    let
      fun sign ss =
        case Substring.getc ss of
          SOME (#"-", rest) => (true, rest)
        | SOME (#"+", rest) => (false, rest)
        | _ => (false, ss)
      val digits = Substring.splitl Char.isDigit
      val (neg, body) = sign (Substring.full s)
      val (whole, rest) = digits body
      val (frac, rest) =
        case Substring.getc rest of
          SOME (#".", r) => digits r
        | _ => (Substring.full "", rest)
      fun orZero ss = if Substring.isEmpty ss then "0" else Substring.string ss
      fun make (eneg, edigits) =
        let
          val e = Substring.dropl (fn c => c = #"0") edigits
          val e = if Substring.size e > 6 then "999999" else orZero e
          val text = orZero whole ^ "." ^ orZero frac
                     ^ "E" ^ (if eneg then "~" else "") ^ e
        in Option.map (fn r => if neg then Real.~ r else r) (realFromString text) end
    in
      if Substring.isEmpty whole andalso Substring.isEmpty frac then NONE
      else
        case Substring.getc rest of
          NONE => make (false, Substring.full "0")
        | SOME (c, r) =>
            if c <> #"e" andalso c <> #"E" then NONE
            else
              let val (eneg, r) = sign r
                  val (ed, r) = digits r
              in if Substring.isEmpty ed orelse not (Substring.isEmpty r) then NONE
                 else make (eneg, ed)
              end
    end

  fun specialFloat s =
    if List.exists (fn x => x = s) [".nan", ".NaN", ".NAN"]
      then SOME (Real.posInf - Real.posInf)
    else if List.exists (fn x => x = s)
              [".inf", ".Inf", ".INF", "+.inf", "+.Inf", "+.INF"]
      then SOME Real.posInf
    else if List.exists (fn x => x = s) ["-.inf", "-.Inf", "-.INF"]
      then SOME Real.negInf
    else NONE

  (* The type a plain scalar resolves to (`s` is already trimmed). *)
  fun resolvePlain s =
    if s = "" orelse s = "null" orelse s = "Null" orelse s = "NULL" orelse s = "~"
      then Null
    else if s = "true" orelse s = "True" orelse s = "TRUE" then Bool true
    else if s = "false" orelse s = "False" orelse s = "FALSE" then Bool false
    else if looksLikeInt s then
      (case IntInf.fromString s of SOME i => Int i | NONE => Str s)
    else
      case specialFloat s of
        SOME r => Float r
      | NONE => (case floatOfString s of SOME r => Float r | NONE => Str s)

  (* Raise on a plain scalar or key that starts with syntax this parser does not
     support, which would otherwise come back as an ordinary string. *)
  fun checkPlain s =
    if s = "" then ()
    else
      case String.sub (s, 0) of
        #"&" => err ("anchors are not supported: " ^ s)
      | #"*" => err ("aliases are not supported: " ^ s)
      | #"!" => err ("tags are not supported: " ^ s)
      | #"|" => err ("block scalars are not supported: " ^ s)
      | #">" => err ("block scalars are not supported: " ^ s)
      | #"?" => if s = "?" orelse isWs (String.sub (s, 1))
                then err ("complex keys are not supported: " ^ s) else ()
      | _ => ()

  (* Interpret a plain (unquoted, comment-stripped, trimmed) scalar. *)
  fun scalarOfPlain raw =
    let val s = trim raw in checkPlain s; resolvePlain s end

  (* Interpret a scalar token that may be quoted. `s` is already trimmed. *)
  fun scalarOfToken s =
    if s = "" then Null
    else
      let val c0 = String.sub (s, 0) in
        if c0 = #"\"" then Str (parseDoubleQuoted s)
        else if c0 = #"'" then Str (parseSingleQuoted s)
        else scalarOfPlain s
      end

  (* Raise if a mapping repeats a key (YAML 1.2.2 section 3.2.1.1), else build
     it. Sorts the keys so that a large mapping stays O(n log n). *)
  fun mkMap kvs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (x :: xs, y :: ys) =
            (case String.compare (x, y) of
               LESS => x :: merge (xs, y :: ys)
             | GREATER => y :: merge (x :: xs, ys)
             | EQUAL => err ("duplicate key in mapping: " ^ x))
      fun pairs (a :: b :: rest) = merge (a, b) :: pairs rest
        | pairs l = l
      fun sort [] = []
        | sort [l] = l
        | sort ls = sort (pairs ls)
      val _ = sort (List.map (fn (k, _) => [k]) kvs)
    in Map kvs end

  (* ---- flow style: [a, b]  and  {k: v} ------------------------------ *)
  (* A char-index recursive descent over the whole string `s`. Each `flowX`
     returns (value, nextIndex). *)

  fun skipWsAt (s, i) =
    let val n = String.size s
        fun go i = if i < n andalso isSpace (String.sub (s, i)) then go (i + 1) else i
    in go i end

  (* Read a flow scalar / key token up to an index where `isStop` holds (at top
     level of the current flow container), honoring quotes at the start of the
     token. Returns (token, next). *)
  fun readFlowToken (s, i, isStop) =
    let
      val n = String.size s
      fun go (j, acc, depthSq, depthBr) =
        if j >= n then (String.implode (List.rev acc), j)
        else
          let val c = String.sub (s, j) in
            if List.all isSpace acc andalso (c = #"\"" orelse c = #"'") then
              let val (raw, next) = readQuotedRaw (s, j)
              in go (next, List.rev (String.explode raw) @ acc, depthSq, depthBr) end
            else if depthSq = 0 andalso depthBr = 0 andalso isStop j then
              (String.implode (List.rev acc), j)
            else
              let
                val (dSq, dBr) =
                  case c of
                    #"[" => (depthSq + 1, depthBr)
                  | #"]" => (depthSq - 1, depthBr)
                  | #"{" => (depthSq, depthBr + 1)
                  | #"}" => (depthSq, depthBr - 1)
                  | _ => (depthSq, depthBr)
              in go (j + 1, c :: acc, dSq, dBr) end
          end
    in go (i, [], 0, 0) end

  (* Copy a quoted region verbatim (including the surrounding quotes) so the
     scalar interpreter can later decode escapes. Raises on no close. *)
  and readQuotedRaw (s, i) =
    let
      val n = String.size s
      val q = String.sub (s, i)
      fun go (j, acc) =
        if j >= n then err "unterminated quoted string in flow"
        else
          let val c = String.sub (s, j) in
            if q = #"'" andalso c = #"'" then
              if j + 1 < n andalso String.sub (s, j + 1) = #"'"
              then go (j + 2, #"'" :: #"'" :: acc)
              else (String.implode (List.rev (c :: acc)), j + 1)
            else if q = #"\"" andalso c = #"\\" then
              if j + 1 >= n then err "dangling escape in flow string"
              else go (j + 2, String.sub (s, j + 1) :: c :: acc)
            else if c = q then (String.implode (List.rev (c :: acc)), j + 1)
            else go (j + 1, c :: acc)
          end
    in go (i + 1, [String.sub (s, i)]) end

  fun charIn (s, chars) j =
    let val c = String.sub (s, j) in List.exists (fn x => x = c) chars end

  (* Does the `:` at `j` end a plain key inside `[ ]`? Only when followed by
     whitespace or flow punctuation, so `[http://x, 10:30]` holds two strings. *)
  fun isPairColon s j =
    String.sub (s, j) = #":"
    andalso (j + 1 >= String.size s orelse isSpace (String.sub (s, j + 1))
             orelse charIn (s, [#",", #"[", #"]", #"{", #"}"]) (j + 1))

  fun flowValue (s, i) =
    let val i = skipWsAt (s, i)
        val n = String.size s
    in
      if i >= n then err "unexpected end of flow value"
      else
        case String.sub (s, i) of
          #"[" => flowSeq (s, i + 1)
        | #"{" => flowMap (s, i + 1)
        | _ =>
            let val (tok, next) = readFlowToken (s, i, charIn (s, [#",", #"]", #"}"]))
                val tk = trim tok
                val () = if tk = "" then err "empty value in flow collection" else ()
                val v = scalarOfToken tk
            in (v, next) end
    end

  and flowSeq (s, i) =
    let
      val n = String.size s
      fun loop (i, acc) =
        let val i = skipWsAt (s, i) in
          if i >= n then err "unterminated flow sequence"
          else if String.sub (s, i) = #"]" then (Seq (List.rev acc), i + 1)
          else
            let val (v, j) = flowSeqItem (s, i)
                val j = skipWsAt (s, j)
            in
              if j >= n then err "unterminated flow sequence"
              else
                case String.sub (s, j) of
                  #"," => loop (j + 1, v :: acc)
                | #"]" => (Seq (List.rev (v :: acc)), j + 1)
                | _ => err "expected ',' or ']' in flow sequence"
            end
        end
    in
      (* allow an immediate close for [] *)
      let val k = skipWsAt (s, i) in
        if k < n andalso String.sub (s, k) = #"]" then (Seq [], k + 1)
        else loop (i, [])
      end
    end

  (* One entry of a flow sequence: a value, or a single-pair mapping `k: v`.
     A quoted key may be followed directly by its `:`. *)
  and flowSeqItem (s, i) =
    let
      val n = String.size s
      val c0 = String.sub (s, i)
    in
      if c0 = #"[" orelse c0 = #"{" then flowValue (s, i)
      else
        let
          val (ktok, jk) =
            if c0 = #"\"" orelse c0 = #"'" then
              let val (k, j) = readQuotedRaw (s, i) in (k, skipWsAt (s, j)) end
            else
              readFlowToken (s, i, fn j => charIn (s, [#",", #"]", #"}"]) j
                                           orelse isPairColon s j)
        in
          if jk < n andalso String.sub (s, jk) = #":" then
            let
              val key = flowKeyString (ktok, true)
              val jv = skipWsAt (s, jk + 1)
              val (v, j) =
                if jv < n andalso charIn (s, [#",", #"]"]) jv then (Null, jv)
                else flowValue (s, jv)
            in (Map [(key, v)], j) end
          else flowValue (s, i)
        end
    end

  and flowMap (s, i) =
    let
      val n = String.size s
      fun loop (i, acc) =
        let val i = skipWsAt (s, i) in
          if i >= n then err "unterminated flow mapping"
          else if String.sub (s, i) = #"}" then (mkMap (List.rev acc), i + 1)
          else
            let
              val (ktok, jk) = readFlowToken (s, i, charIn (s, [#":", #",", #"}"]))
              val colon = jk < n andalso String.sub (s, jk) = #":"
              val key = flowKeyString (ktok, colon)
              (* a key without `:`, or with nothing after it, has a null value *)
              val (v, jv) =
                if colon then
                  let val jv = skipWsAt (s, jk + 1) in
                    if jv < n andalso charIn (s, [#",", #"}"]) jv then (Null, jv)
                    else flowValue (s, jv)
                  end
                else (Null, jk)
              val jv = skipWsAt (s, jv)
            in
              if jv >= n then err "unterminated flow mapping"
              else
                case String.sub (s, jv) of
                  #"," => loop (jv + 1, (key, v) :: acc)
                | #"}" => (mkMap (List.rev ((key, v) :: acc)), jv + 1)
                | _ => err "expected ',' or '}' in flow mapping"
            end
        end
    in
      let val k = skipWsAt (s, i) in
        if k < n andalso String.sub (s, k) = #"}" then (Map [], k + 1)
        else loop (i, [])
      end
    end

  (* A flow/mapping key as a string; decode quotes but keep scalars textual.
     `colon` says whether a `:` follows `raw`: directly after a `?` it makes the
     `?` a plain key instead of the complex-key indicator. *)
  and flowKeyString (raw, colon) =
    let
      val s = trim raw
      val c0 = if s = "" then err "empty key in flow mapping" else String.sub (s, 0)
    in
      if c0 = #"\"" then parseDoubleQuoted s
      else if c0 = #"'" then parseSingleQuoted s
      else if c0 = #"[" orelse c0 = #"{" then
        err ("complex keys are not supported: " ^ s)
      else if colon andalso raw = "?" then s
      else (checkPlain s; s)
    end

  (* Parse a whole string as a flow value, requiring all input consumed. *)
  fun parseFlow s =
    let val (v, j) = flowValue (s, 0)
        val j = skipWsAt (s, j)
    in if j <> String.size s then err "trailing data after flow value" else v end

  (* Interpret an inline value string (right of `key:`, or a `- ` item, or a
     whole single-line document): flow collection, quoted, or plain scalar. *)
  fun inlineValue raw =
    let val s = trim raw in
      if s = "" then Null
      else
        let val c0 = String.sub (s, 0) in
          if c0 = #"[" orelse c0 = #"{" then parseFlow s
          else scalarOfToken s
        end
    end

  (* ---- block style: indentation-driven recursive descent ------------ *)

  (* Indentation (count of leading spaces), whether a tab follows those spaces,
     and the remaining content of a raw source line. Blank / comment-only lines
     are filtered out before block parsing. *)
  type line = { indent : int, tab : bool, text : string }

  fun countIndent s =
    let val n = String.size s
        fun go i = if i < n andalso String.sub (s, i) = #" " then go (i + 1) else i
    in go 0 end

  fun splitLines s = String.fields (fn c => c = #"\n") s

  (* Drop trailing CR, strip comments, compute indent; keep only meaningful. *)
  fun toLines src =
    let
      fun clean raw =
        let val raw = if String.size raw > 0
                         andalso String.sub (raw, String.size raw - 1) = #"\r"
                      then String.substring (raw, 0, String.size raw - 1)
                      else raw
            val noComment = stripComment raw
            val indent = countIndent noComment
            val tab = indent < String.size noComment
                      andalso String.sub (noComment, indent) = #"\t"
            val text = trim noComment
        in
          if String.isPrefix "%" raw
          then err ("directives are not supported: " ^ text) else ();
          { indent = indent, tab = tab, text = text }
        end
      val all = List.map clean (splitLines src)
    in List.filter (fn {text, ...} => text <> "") all end

  fun isSeqLine (ln : line) =
    let val t = #text ln in
      t = "-" orelse (String.size t >= 2 andalso String.sub (t, 0) = #"-"
                      andalso String.sub (t, 1) = #" ")
    end

  (* Find the `:` that separates a block mapping key from its value, ignoring
     colons inside quotes/flow collections. Returns SOME idx or NONE. *)
  val findMapColon = scanLine MapColon

  (* Parse a block of lines, all logically at >= `minIndent`. Returns the
     value formed by the lines whose indent equals the block's base indent. *)
  fun parseBlock (lines : line list) : t =
    case lines of
      [] => Null
    | (first :: _) =>
        let val base = #indent first in
          if isSeqLine first then parseBlockSeq (base, lines)
          else parseBlockMap (base, lines)
        end

  (* Group lines into the first item at `base` plus its (more-indented) body,
     returning (bodyLines, rest). *)
  and takeChildren (base, lines) =
    let
      fun go (acc, []) = (List.rev acc, [])
        | go (acc, (ln :: rest)) =
            if #indent ln > base then go (ln :: acc, rest)
            else (List.rev acc, ln :: rest)
    in go ([], lines) end

  (* The lines of a sequence written at the indent of its parent key:
       key:
       - a
       - b
     Returns ([], lines) when `lines` does not start with one. *)
  and takeSeqAt (base, lines) =
    let
      fun go (acc, []) = (List.rev acc, [])
        | go (acc, (ln :: rest)) =
            if #indent ln > base orelse (#indent ln = base andalso isSeqLine ln)
            then go (ln :: acc, rest)
            else (List.rev acc, ln :: rest)
    in go ([], lines) end

  and parseBlockSeq (base, lines) =
    let
      fun loop (acc, []) = Seq (List.rev acc)
        | loop (acc, (ln :: rest)) =
            if #indent ln <> base then err "inconsistent indentation in sequence"
            else if not (isSeqLine ln) then err "expected sequence item '-'"
            else
              let
                val t = #text ln
                val afterDash = if t = "-" then "" else String.extract (t, 1, NONE)
                val itemText = trim afterDash
                (* the column where the item's own text starts *)
                val itemIndent =
                  base + 1 + String.size afterDash - String.size itemText
                val itemLine = { indent = itemIndent, tab = false, text = itemText }
                val (children, rest') = takeChildren (base, rest)
              in
                if itemText = "" then
                  (* value is the nested block on following lines *)
                  let val v = if null children then Null else parseBlock children
                  in loop (v :: acc, rest') end
                else if String.size itemText > 0
                        andalso (String.sub (itemText, 0) = #"[")
                  then loop (inlineValue itemText :: acc, joinBack (children, rest'))
                else if String.size itemText > 0
                        andalso (String.sub (itemText, 0) = #"{")
                  then loop (inlineValue itemText :: acc, joinBack (children, rest'))
                else if isSeqLine itemLine orelse isSome (findMapColon itemText) then
                  (* the item itself begins a mapping or sequence inline
                     ("- key: v", "- - a"): parse it with its children as a
                     block at the column where its text starts *)
                  loop (parseBlock (itemLine :: children) :: acc, rest')
                else if null children
                  then loop (inlineValue itemText :: acc, rest')
                else err "unexpected indented block after scalar item"
              end
      and joinBack (children, rest) =
        (* scalar/flow items take no children; push them back as siblings *)
        children @ rest
    in loop ([], lines) end

  and parseBlockMap (base, lines) =
    let
      fun loop (acc, []) = mkMap (List.rev acc)
        | loop (acc, (ln :: rest)) =
            if #indent ln <> base then err "inconsistent indentation in mapping"
            else if isSeqLine ln then err "unexpected sequence item in mapping"
            else
              let
                val t = #text ln
              in
                case findMapColon t of
                  NONE => err ("expected 'key: value' but got: " ^ t)
                | SOME ci =>
                    let
                      val key = flowKeyString (String.substring (t, 0, ci), true)
                      val valRaw =
                        if ci + 1 >= String.size t then ""
                        else trim (String.extract (t, ci + 1, NONE))
                      val (children, rest') =
                        case takeChildren (base, rest) of
                          ([], _) => if valRaw = "" then takeSeqAt (base, rest)
                                     else ([], rest)
                        | taken => taken
                    in
                      if valRaw <> "" then
                        (* inline value; children (if any) would be illegal here
                           unless valRaw is empty, so treat children as siblings
                           only when there are none *)
                        if null children then
                          loop ((key, inlineValue valRaw) :: acc, rest')
                        else err "unexpected indented block after inline value"
                      else
                        let val v = if null children then Null
                                    else parseBlock children
                        in loop ((key, v) :: acc, rest') end
                    end
              end
    in loop ([], lines) end

  (* ---- document-level driver --------------------------------------- *)

  fun parseDoc src =
    let
      val lines = toLines src
      fun block () =
        if List.exists #tab lines
        then err "tab character used for indentation"
        else parseBlock lines
    in
      case lines of
        [] => Null
      | [ln] =>
          let val t = #text ln in
            if isSeqLine ln then block ()
            else (case findMapColon t of
                    SOME _ => block ()
                  | NONE => inlineValue t)
          end
      | _ => block ()
    end

  fun parse src = parseDoc src

  (* Split on lines that are exactly `---` (after trimming). Each `---` starts a
     document, `Null` if nothing follows it; text before the first one is a
     document only if it has content. *)
  fun parseAll src =
    let
      val rawLines = splitLines src
      fun isSep raw =
        let val l = trim (if String.size raw > 0
                             andalso String.sub (raw, String.size raw - 1) = #"\r"
                          then String.substring (raw, 0, String.size raw - 1)
                          else raw)
        in l = "---" end
      fun group ([], cur, acc) = List.rev (List.rev cur :: acc)
        | group (l :: ls, cur, acc) =
            if isSep l then group (ls, [], List.rev cur :: acc)
            else group (ls, l :: cur, acc)
      val texts = List.map (String.concatWith "\n") (group (rawLines, [], []))
    in
      case texts of
        first :: (rest as _ :: _) =>
          if null (toLines first) then List.map parse rest else List.map parse texts
      | _ => List.map parse texts
    end

  (* ---- serialization ----------------------------------------------- *)

  fun isControl c = Char.ord c < 0x20 orelse Char.ord c = 0x7F

  (* YAML 1.2 octal (0o17) and hex (0x1F) integers: strings to this parser, but
     numbers to others. *)
  fun looksLikeRadixInt s =
    let fun body p = String.size s > 2 andalso CharVector.all p (String.extract (s, 2, NONE))
    in
      (String.isPrefix "0x" s andalso body Char.isHexDigit)
      orelse (String.isPrefix "0o" s andalso body (fn c => c >= #"0" andalso c <= #"7"))
    end

  (* Must the string be quoted to read back as itself, here or in another YAML
     reader? *)
  fun needsQuote s =
    (case resolvePlain s of Str _ => false | _ => true)
    orelse looksLikeRadixInt s
    orelse s = "..." orelse s = "?"
    orelse CharVector.exists
             (fn c => c = #":" orelse c = #"#" orelse c = #"[" orelse c = #"]"
                      orelse c = #"{" orelse c = #"}" orelse c = #","
                      orelse c = #"\"" orelse c = #"'" orelse isControl c) s
    orelse CharVector.exists (fn c => c = String.sub (s, 0)) "-&*!%@`|>"
    orelse String.isPrefix "? " s
    orelse isWs (String.sub (s, 0))
    orelse isWs (String.sub (s, String.size s - 1))

  fun quoteStr s =
    let
      fun esc c =
        case c of
          #"\"" => "\\\"" | #"\\" => "\\\\" | #"\n" => "\\n"
        | #"\t" => "\\t" | #"\r" => "\\r"
        | _ => if isControl c
               then "\\x" ^ StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX (Char.ord c))
               else String.str c
    in "\"" ^ String.concat (List.map esc (String.explode s)) ^ "\"" end

  (* Deterministic real formatting: Real.toString picks a shortest-repr
     algorithm that MLton and Poly/ML do not agree on for every value (e.g.
     0.001 prints as "1E~3" under one and "0.001" under the other), which
     would make Yaml.toString/toJsonString output depend on the compiler.
     This instead searches Real.fmt FIX(0), FIX(1), ... for the first
     fixed-decimal rendering that reparses to the same real -- Real.fmt is
     byte-identical across both compilers, so this is too. Values that need
     more than 17 decimals fall back to the shortest scientific form that
     reparses, with the exponent written `e-N`. The result always has a fraction
     or an exponent, so it reads back as a float, and is a valid JSON number.
     NaN and the infinities are the caller's business. *)
  fun fmtRealDet r =
    let
      val a = Real.abs r
      fun fixed n =
        if n > 17 then NONE
        else
          let val s = Real.fmt (StringCvt.FIX (SOME n)) a
          in case realFromString s of
                 SOME a' => if Real.== (a', a) then SOME s else fixed (n + 1)
               | NONE => fixed (n + 1)
          end
      fun scientific n =
        let val s = Real.fmt (StringCvt.SCI (SOME n)) a
        in
          if n >= 16 then s
          else case realFromString s of
                 SOME a' => if Real.== (a', a) then s else scientific (n + 1)
               | NONE => scientific (n + 1)
        end
      val body =
        case fixed 0 of
          SOME s => if CharVector.exists (fn c => c = #".") s then s else s ^ ".0"
        | NONE => String.translate
                    (fn #"E" => "e" | #"~" => "-" | c => String.str c) (scientific 0)
    in if Real.signBit r then "-" ^ body else body end

  (* SML prints a leading "~" for negative numbers; YAML and JSON use "-". *)
  fun fmtInt i =
    if i < 0 then "-" ^ IntInf.toString (IntInf.~ i) else IntInf.toString i

  fun scalarToString v =
    case v of
      Null => "null"
    | Bool true => "true"
    | Bool false => "false"
    | Int i => fmtInt i
    | Float r =>
        if Real.isNan r then ".nan"
        else if Real.== (r, Real.posInf) then ".inf"
        else if Real.== (r, Real.negInf) then "-.inf"
        else fmtRealDet r
    | Str s => if needsQuote s then quoteStr s else s
    | _ => raise Fail "scalarToString: not a scalar"

  fun isScalar (Seq _) = false
    | isScalar (Map _) = false
    | isScalar _ = true

  fun isEmptyColl (Seq []) = true
    | isEmptyColl (Map []) = true
    | isEmptyColl _ = false

  fun indentStr n = CharVector.tabulate (n, fn _ => #" ")

  fun scalarOrEmpty (Seq []) = "[]"
    | scalarOrEmpty (Map []) = "{}"
    | scalarOrEmpty v = scalarToString v

  fun emit (v, ind) =
    case v of
      Seq [] => indentStr ind ^ "[]\n"
    | Map [] => indentStr ind ^ "{}\n"
    | Seq xs => String.concat (List.map (fn x => emitSeqItem (x, ind)) xs)
    | Map kvs => String.concat (List.map (fn kv => emitMapEntry (kv, ind)) kvs)
    | _ => indentStr ind ^ scalarToString v ^ "\n"

  and emitSeqItem (x, ind) =
    if isScalar x orelse isEmptyColl x then
      indentStr ind ^ "- " ^ scalarOrEmpty x ^ "\n"
    else
      indentStr ind ^ "-\n" ^ emit (x, ind + 2)

  and emitMapEntry ((k, v), ind) =
    let val key = if needsQuote k then quoteStr k else k in
      if isScalar v orelse isEmptyColl v then
        indentStr ind ^ key ^ ": " ^ scalarOrEmpty v ^ "\n"
      else
        indentStr ind ^ key ^ ":\n" ^ emit (v, ind + 2)
    end

  fun toString v =
    case v of
      Seq [] => "[]"
    | Map [] => "{}"
    | Seq _ => rtrim (emit (v, 0))
    | Map _ => rtrim (emit (v, 0))
    | _ => scalarToString v

  (* Indentation-step-configurable emitter (mirrors `emit` but uses `step`
     spaces per level instead of a fixed 2). *)
  fun emitN (step, v, ind) =
    case v of
      Seq [] => indentStr ind ^ "[]\n"
    | Map [] => indentStr ind ^ "{}\n"
    | Seq xs => String.concat (List.map (fn x => emitSeqItemN (step, x, ind)) xs)
    | Map kvs => String.concat (List.map (fn kv => emitMapEntryN (step, kv, ind)) kvs)
    | _ => indentStr ind ^ scalarToString v ^ "\n"

  and emitSeqItemN (step, x, ind) =
    if isScalar x orelse isEmptyColl x then
      indentStr ind ^ "- " ^ scalarOrEmpty x ^ "\n"
    else
      indentStr ind ^ "-\n" ^ emitN (step, x, ind + step)

  and emitMapEntryN (step, (k, v), ind) =
    let val key = if needsQuote k then quoteStr k else k in
      if isScalar v orelse isEmptyColl v then
        indentStr ind ^ key ^ ": " ^ scalarOrEmpty v ^ "\n"
      else
        indentStr ind ^ key ^ ":\n" ^ emitN (step, v, ind + step)
    end

  fun toStringIndent step v =
    if step < 1 then raise Fail "Yaml.toStringIndent: step must be at least 1"
    else
    case v of
      Seq [] => "[]"
    | Map [] => "{}"
    | Seq _ => rtrim (emitN (step, v, 0))
    | Map _ => rtrim (emitN (step, v, 0))
    | _ => scalarToString v

  (* ---- JSON bridge -------------------------------------------------- *)

  datatype json
    = JNull
    | JBool  of bool
    | JInt   of IntInf.int
    | JFloat of real
    | JStr   of string
    | JArr   of json list
    | JObj   of (string * json) list

  fun toJson v =
    case v of
      Null    => JNull
    | Bool b  => JBool b
    | Int i   => JInt i
    | Float r => JFloat r
    | Str s   => JStr s
    | Seq xs  => JArr (List.map toJson xs)
    | Map kvs => JObj (List.map (fn (k, v) => (k, toJson v)) kvs)

  fun fromJson j =
    case j of
      JNull    => Null
    | JBool b  => Bool b
    | JInt i   => Int i
    | JFloat r => Float r
    | JStr s   => Str s
    | JArr xs  => Seq (List.map fromJson xs)
    | JObj kvs => Map (List.map (fn (k, v) => (k, fromJson v)) kvs)

  fun jsonQuote s =
    let
      fun esc c =
        case c of
          #"\"" => "\\\""
        | #"\\" => "\\\\"
        | #"\n" => "\\n"
        | #"\t" => "\\t"
        | #"\r" => "\\r"
        | #"\b" => "\\b"
        | #"\f" => "\\f"
        | _ =>
            if Char.ord c < 0x20 then
              let val h = Int.fmt StringCvt.HEX (Char.ord c)
              in "\\u" ^ StringCvt.padLeft #"0" 4 h end
            else String.str c
    in "\"" ^ String.concat (List.map esc (String.explode s)) ^ "\"" end

  fun jsonToString j =
    case j of
      JNull    => "null"
    | JBool b  => if b then "true" else "false"
    | JInt i   => fmtInt i
    | JFloat r => if Real.isFinite r then fmtRealDet r else "null"
    | JStr s   => jsonQuote s
    | JArr xs  => "[" ^ String.concatWith "," (List.map jsonToString xs) ^ "]"
    | JObj kvs =>
        "{" ^ String.concatWith ","
                (List.map (fn (k, v) => jsonQuote k ^ ":" ^ jsonToString v) kvs)
        ^ "}"

  fun toJsonString v = jsonToString (toJson v)
end
