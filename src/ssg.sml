(* ssg.sml -- pure static-site-generator core.

   frontmatter + markdown + template -> HTML, with no filesystem IO. Markdown
   rendering is delegated to the vendored sml-markdown and templating to the
   vendored sml-template; this module only wires them together and parses a
   tiny `key: value` frontmatter block. Everything is pure and deterministic. *)

structure Ssg :> SSG =
struct
  fun trim s =
    Substring.string
      (Substring.dropr Char.isSpace (Substring.dropl Char.isSpace (Substring.full s)))

  (* The line starting at offset `i`, without its "\n", and the offset of the
     next line; NONE when the source ends without a newline. *)
  fun lineAt (s, i) =
    let
      val (line, rest) = Substring.splitl (fn c => c <> #"\n") (Substring.extract (s, i, NONE))
    in
      (Substring.string line,
       if Substring.isEmpty rest then NONE else SOME (i + Substring.size line + 1))
    end

  (* A delimiter line: "---", then only spaces, tabs or the CR of a CRLF. *)
  fun isDelimiter line =
    String.isPrefix "---" line
    andalso CharVector.all (fn c => c = #" " orelse c = #"\t" orelse c = #"\r")
                           (String.extract (line, 3, NONE))

  (* Parse a single "key: value" frontmatter line; NONE for a blank or
     colon-less line. A commented-out pair keeps its `#` in the key. *)
  fun parseLine line =
    let
      val (k, r) = Substring.splitl (fn c => c <> #":") (Substring.full line)
    in
      if Substring.isEmpty r then NONE
      else
        let
          val key = trim (Substring.string k)
          val value = trim (Substring.string (Substring.triml 1 r))
        in
          if key = "" then NONE else SOME (key, value)
        end
    end

  fun parseFrontmatter source =
    let
      val none = { frontmatter = [], body = source }
      (* a UTF-8 byte order mark before the block is skipped *)
      val start = if String.isPrefix "\239\187\191" source then 3 else 0
      (* read lines up to the closing delimiter, which may end the source *)
      fun block (i, lines) =
        case lineAt (source, i) of
            (line, next) =>
              if isDelimiter line then
                close (List.rev lines, case next of SOME k => String.extract (source, k, NONE)
                                                  | NONE => "")
              else
                (case next of SOME k => block (k, line :: lines) | NONE => none)
      (* Text that holds no pair at all, not even a commented-out one, is not
         frontmatter but Markdown between two thematic breaks, so it stays in
         the body. *)
      and close (lines, body) =
        case List.mapPartial parseLine lines of
            [] => if List.all (fn l => trim l = "") lines
                  then { frontmatter = [], body = body } else none
          | pairs => { frontmatter = List.filter (not o String.isPrefix "#" o #1) pairs
                     , body = body }
    in
      case lineAt (source, start) of
          (line, SOME k) => if isDelimiter line then block (k, []) else none
        | (_, NONE) => none
    end

  (* sml-template reads `{{a.b}}` as key `b` of the map `a`, so dotted keys
     become nested maps. The first of two equal keys wins, and a plain key `a`
     wins over any `a.b`. *)
  fun nest [] = []
    | nest (([], _) :: rest) = nest rest
    | nest (pairs as ((k :: _, _) :: _)) =
        let
          val (mine, others) =
            List.partition (fn (k' :: _, _) => k' = k | ([], _) => false) pairs
          val value =
            case List.find (fn (ks, _) => List.length ks = 1) mine of
                SOME (_, v) => Template.Str v
              | NONE => Template.Map (nest (List.map (fn (ks, v) => (List.drop (ks, 1), v)) mine))
        in (k, value) :: nest others end

  val markdownToHtml = Markdown.toHtml

  fun renderPage { template, source } =
    let
      val { frontmatter, body } = parseFrontmatter source
      val html = markdownToHtml body
      (* `content` is listed first so the rendered HTML always wins over any
         frontmatter key that happens to be named "content". *)
      val pairs = ("content", Template.Str html)
                  :: nest (List.map (fn (k, v) => (String.tokens (fn c => c = #".") k, v))
                                    frontmatter)
    in
      Template.renderString template (Template.Map pairs)
    end

  fun renderSite { template } pages =
    List.map (fn (name, source) => (name, renderPage { template = template, source = source }))
             pages
end
