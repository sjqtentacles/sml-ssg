(* test.sml -- canonical SSG pipeline vectors.

   Expected HTML strings are pinned exactly (the markdown/template output is
   stable), so the suite verifies byte-identical behaviour across MLton and
   Poly/ML. *)

structure Tests =
struct
  open Harness

  fun fmStr pairs = String.concatWith ";" (List.map (fn (k, v) => k ^ "=" ^ v) pairs)

  (* The headline canonical vector from the spec. *)
  val page =
    "---\ntitle: Hello\nauthor: me\n---\n# Heading\n\nSome **bold** text and a [link](https://x)."
  val pageBody = "# Heading\n\nSome **bold** text and a [link](https://x)."
  val pageBodyHtml =
    "<h1>Heading</h1><p>Some <strong>bold</strong> text and a <a href=\"https://x\">link</a>.</p>"
  val docTemplate = "<!doctype html><title>{{title}}</title><body>{{{content}}}</body>"
  val pageHtml =
    "<!doctype html><title>Hello</title><body>" ^ pageBodyHtml ^ "</body>"

  fun suiteFrontmatter () =
    let
      val { frontmatter, body } = Ssg.parseFrontmatter page
      val none = Ssg.parseFrontmatter "no frontmatter here\njust text"
      val empty = Ssg.parseFrontmatter "---\n---\nbody text"
      val colon = Ssg.parseFrontmatter "---\nurl: http://x:8080/p\n---\nx"
    in
      section "frontmatter parsing";
      checkString "pairs parsed in order" ("title=Hello;author=me", fmStr frontmatter);
      checkString "body separated" (pageBody, body);
      checkString "no frontmatter -> empty pairs" ("", fmStr (#frontmatter none));
      checkString "no frontmatter -> body unchanged"
        ("no frontmatter here\njust text", #body none);
      checkString "empty block -> empty pairs" ("", fmStr (#frontmatter empty));
      checkString "empty block -> body" ("body text", #body empty);
      checkString "value may contain colons" ("url=http://x:8080/p", fmStr (#frontmatter colon))
    end

  (* source, expected pairs, expected body *)
  fun checkParse name source (pairs, body) =
    let val r = Ssg.parseFrontmatter source
    in checkString name (pairs ^ "|" ^ body, fmStr (#frontmatter r) ^ "|" ^ #body r) end

  fun suiteDelimiters () =
    let
      fun unchanged name source = checkParse name source ("", source)
      fun page template source = Ssg.renderPage { template = template, source = source }
    in
      section "frontmatter delimiters and comments";
      checkParse "CRLF source" "---\r\ntitle: Hi\r\n---\r\nbody" ("title=Hi", "body");
      checkParse "delimiters with trailing blanks" "--- \ntitle: Hi\n---\t \nbody"
        ("title=Hi", "body");
      checkParse "byte order mark" "\239\187\191---\ntitle: Hi\n---\nbody" ("title=Hi", "body");
      checkParse "closing delimiter at end of source" "---\na: 1\n---" ("a=1", "");
      checkParse "blank block" "---\n\n---\nbody" ("", "body");
      checkParse "comment lines skipped" "---\n# note: x\na: 1\n  #b: 2\n---\nbody" ("a=1", "body");
      checkParse "block with only a commented-out pair" "---\n# title: Hi\n---\nbody" ("", "body");
      unchanged "thematic breaks around text" "---\nIntro\n---\nMore";
      unchanged "thematic breaks around a heading" "---\n# Intro\n---\nMore";
      unchanged "four dashes do not open a block" "----\na: 1\n---\nbody";
      unchanged "unclosed block" "---\r\na: 1\r\nbody";
      unchanged "byte order mark without a block" "\239\187\191text";
      section "dotted frontmatter keys";
      checkString "dotted key" ("X", page "{{site.name}}" "---\nsite.name: X\n---\n");
      checkString "shared prefix, first duplicate wins"
        ("T,I", page "{{og.title}},{{og.image}}"
                  "---\nog.title: T\nog.image: I\nog.title: U\n---\n");
      checkString "plain key wins when listed first"
        ("X,", page "{{site}},{{site.name}}" "---\nsite: X\nsite.name: Y\n---\n");
      checkString "plain key wins when listed last"
        ("X,", page "{{site}},{{site.name}}" "---\nsite.name: Y\nsite: X\n---\n");
      checkString "content.x cannot replace content"
        ("<p>b</p>", page "{{{content}}}" "---\ncontent.x: Y\n---\nb")
    end

  fun suiteMarkdown () =
    ( section "markdown rendering"
    ; checkString "markdownToHtml of body" (pageBodyHtml, Ssg.markdownToHtml pageBody)
    ; checkString "markdownToHtml heading" ("<h1>A</h1>", Ssg.markdownToHtml "# A")
    ; checkString "markdownToHtml paragraph" ("<p>plain</p>", Ssg.markdownToHtml "plain") )

  fun suiteRenderPage () =
    ( section "renderPage pipeline"
    ; checkString "full page rendered"
        (pageHtml, Ssg.renderPage { template = docTemplate, source = page })
    ; checkString "triple-brace injects content raw"
        ("A &amp; B|<p>plain</p>",
         Ssg.renderPage { template = "{{title}}|{{{content}}}"
                        , source = "---\ntitle: A & B\n---\nplain" })
    ; checkString "no frontmatter still renders body"
        ("<p>no fm here</p>",
         Ssg.renderPage { template = "{{{content}}}", source = "no fm here" }) )

  fun suiteRenderSite () =
    let
      val tpl = "<t>{{title}}</t>{{{content}}}"
      val pages =
        [ ("a", "---\ntitle: A\n---\n# A")
        , ("b", "---\ntitle: B\n---\n# B")
        , ("c", "---\ntitle: C\n---\n# C") ]
      val out = Ssg.renderSite { template = tpl } pages
    in
      section "renderSite";
      checkStringList "names preserved in order" (["a","b","c"], List.map #1 out);
      checkStringList "html bodies in order"
        ([ "<t>A</t><h1>A</h1>", "<t>B</t><h1>B</h1>", "<t>C</t><h1>C</h1>" ],
         List.map #2 out);
      checkInt "site length matches input" (3, List.length out)
    end

  fun run () =
    ( reset ()
    ; suiteFrontmatter ()
    ; suiteDelimiters ()
    ; suiteMarkdown ()
    ; suiteRenderPage ()
    ; suiteRenderSite ()
    ; Harness.run () )
end
