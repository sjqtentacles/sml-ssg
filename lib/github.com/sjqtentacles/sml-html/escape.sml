(* escape.sml -- context-aware HTML escaping. *)

structure Escape :> ESCAPE =
struct
  fun escapeChar #"&" = "&amp;"
    | escapeChar #"<" = "&lt;"
    | escapeChar #">" = "&gt;"
    | escapeChar #"\"" = "&quot;"
    | escapeChar #"'" = "&#x27;"
    | escapeChar c = String.str c

  fun text s = String.translate escapeChar s

  (* Same conservative rules; quoting is the caller's job (the renderer always
     emits attributes as name="value"). *)
  val attr = text

  fun safeNameChar c =
    Char.isAlphaNum c orelse c = #"-" orelse c = #"_"

  fun isSafeAttrName s = s <> "" andalso CharVector.all safeNameChar s

  fun isAttrName s =
    let
      fun ok c = safeNameChar c orelse c = #":" orelse c = #"." orelse c = #"@"
    in
      s <> "" andalso CharVector.all ok s
      andalso (safeNameChar (String.sub (s, 0)) orelse String.sub (s, 0) = #"@")
    end

  (* ---- URLs ----------------------------------------------------------- *)

  fun lower s = String.map Char.toLower s

  fun urlScheme url =
    let
      val n = size url
      (* the scheme so far, in reverse *)
      fun go (i, acc) =
        if i >= n then NONE
        else
          let val c = String.sub (url, i)
          in
            if c <= #" " then go (i + 1, acc)
            else if c = #":" then SOME (String.implode (List.rev acc))
            else if c = #"/" orelse c = #"?" orelse c = #"#" then NONE
            else go (i + 1, Char.toLower c :: acc)
          end
    in
      go (0, [])
    end

  val defaultUrlSchemes = ["http", "https", "mailto", "tel"]

  fun isSafeUrl schemes url =
    case urlScheme url of
        NONE => true
      | SOME scheme => List.exists (fn s => lower s = scheme) schemes

  fun srcsetUrls s =
    let
      val n = size s
      fun isWs c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
                   orelse c = #"\012"
      fun skipSeparators i =
        if i < n andalso (isWs (String.sub (s, i)) orelse String.sub (s, i) = #",")
        then skipSeparators (i + 1) else i
      fun urlEnd i = if i < n andalso not (isWs (String.sub (s, i))) then urlEnd (i + 1) else i
      (* Descriptors run to the next comma outside parentheses. Parentheses do
         not nest: the spec has one "in parens" state, which the first ")"
         leaves, so after "(()" a comma ends the candidate. *)
      fun skipDescriptors (i, inParens) =
        if i >= n then i
        else
          case String.sub (s, i) of
              #"(" => skipDescriptors (i + 1, true)
            | #")" => skipDescriptors (i + 1, false)
            | #"," => if inParens then skipDescriptors (i + 1, true) else i + 1
            | _ => skipDescriptors (i + 1, inParens)
      fun dropCommas (start, stop) =
        if stop > start andalso String.sub (s, stop - 1) = #","
        then dropCommas (start, stop - 1) else stop
      fun go (i, acc) =
        let val start = skipSeparators i
        in
          if start >= n then List.rev acc
          else
            let
              val stop = urlEnd start
              val stop' = dropCommas (start, stop)
              val url = String.substring (s, start, stop' - start)
              (* a comma at the end of the URL ends the candidate *)
              val next = if stop' < stop then stop else skipDescriptors (stop, false)
            in
              go (next, url :: acc)
            end
        end
    in
      go (0, [])
    end

  (* ---- Script and style strings --------------------------------------- *)

  val hexDigits = "0123456789ABCDEF"
  fun hex2 c =
    let val k = Char.ord c
    in String.implode [String.sub (hexDigits, k div 16), String.sub (hexDigits, k mod 16)] end

  fun jsString s =
    let
      val n = size s
      fun special c =
        c < #" " orelse c = #"\127" orelse Char.contains "\"'`$<>&/=" c
      fun go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else
          let val c = String.sub (s, i)
          in
            if c = #"\\" then go (i + 1, "\\\\" :: acc)
            else if special c then go (i + 1, ("\\x" ^ hex2 c) :: acc)
            else if c = #"\226" andalso i + 2 < n
                    andalso String.sub (s, i + 1) = #"\128"
                    andalso (String.sub (s, i + 2) = #"\168"
                             orelse String.sub (s, i + 2) = #"\169")
            then go (i + 3, (if String.sub (s, i + 2) = #"\168"
                             then "\\u2028" else "\\u2029") :: acc)
            else go (i + 1, String.str c :: acc)
          end
    in
      go (0, [])
    end

  fun cssString s =
    let
      fun esc c =
        if Char.isAlphaNum c orelse c >= #"\128" then String.str c
        else if c = #"\000" then "\\fffd "
        else "\\" ^ String.map Char.toLower (Int.fmt StringCvt.HEX (Char.ord c)) ^ " "
    in
      String.translate esc s
    end
end
