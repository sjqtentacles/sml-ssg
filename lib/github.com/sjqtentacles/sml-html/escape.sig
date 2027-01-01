(* escape.sig

   Escaping for the places where data meets HTML, and the checks that go with
   them. Each function is for one context; using one in another context is not
   safe.

     - `text`, `attr` : element text and double-quoted attribute values. They
                        are one function: both replace & < > " and '.
     - `isSafeAttrName`, `isAttrName` : attribute names are not escaped but
                        checked, and a bad name is dropped by the renderer.
     - `urlScheme`, `isSafeUrl`, `srcsetUrls` : what a URL attribute would make
                        a browser do, judged by its scheme.
     - `jsString`     : the inside of a JavaScript string literal.
     - `cssString`    : the inside of a CSS string.

   `text` replaces all five characters everywhere, which is safe for both text
   and quoted attribute values (OWASP Cross Site Scripting Prevention Cheat
   Sheet, rules 1 and 2). *)

signature ESCAPE =
sig
  (* Escape for HTML text content / quoted attribute values. *)
  val text : string -> string
  val attr : string -> string

  (* True if a string is a safe unquoted HTML attribute *name* (letters,
     digits, '-', '_'). *)
  val isSafeAttrName : string -> bool

  (* As isSafeAttrName, and also ':', '.' and '@' after the first character or
     as the first ('@'), so that "xlink:href", "xml:lang", "v-on:click",
     "x-on:click.away" and "@click" pass. None of these characters can end a
     tag or an attribute. *)
  val isAttrName : string -> bool

  (* ---- URLs -----------------------------------------------------------

     These look at a URL the way a browser does before it decides what the URL
     is (WHATWG URL, 4.4 "URL parsing": leading and trailing C0 controls and
     spaces are stripped, tabs and newlines are removed everywhere, and the
     scheme is matched without regard to case). To stay on the safe side every
     byte <= 0x20 is removed wherever it stands, and a scheme is whatever
     stands before the first ':' that comes before any '/', '?' or '#'. *)

  (* The scheme, lower-cased, or NONE for a relative reference ("/a", "a/b:c",
     "?q=a:b", "#x:y", "//host/path", ""). What is returned is not checked to
     be a well-formed scheme: "1:2" gives SOME "1" and ":x" gives SOME "". *)
  val urlScheme : string -> string option

  (* http, https, mailto, tel. *)
  val defaultUrlSchemes : string list

  (* `isSafeUrl schemes url`: the URL is relative, or its scheme is one of
     `schemes` (compared without regard to case). So "javascript:alert(1)",
     " JaVa\tScRiPt:alert(1)", "data:text/html,..." and "vbscript:x" are all
     false with the default list. A protocol-relative "//host/path" is
     relative, hence true: it goes wherever the page's own scheme goes. *)
  val isSafeUrl : string list -> string -> bool

  (* The URLs of a `srcset` or `imagesrcset` value, in order, without their
     width and density descriptors (WHATWG HTML 4.8.4.3.8 "Parsing a srcset
     attribute": candidates are separated by commas, a URL runs to the next
     white space, and commas at its end are not part of it; a comma inside
     parentheses does not separate, and parentheses do not nest).
     "a.png 1x, b.png 2x" gives ["a.png", "b.png"]. Candidates a browser would
     reject for a bad descriptor are still listed. *)
  val srcsetUrls : string -> string list

  (* ---- Script and style strings --------------------------------------- *)

  (* The body of a JavaScript string literal, without the quotes: write
     "'" ^ jsString s ^ "'" (or with double quotes or backticks) into a script.

     Backslash becomes \\. The three quotes, '$', '<', '>', '&', '/', '=' and
     every control character become \xHH, and the line separators U+2028 and
     U+2029 become \u2028 and \u2029 (ECMA-262, 12.9.4 "String Literals";
     both forms are valid there and in template literals). Other bytes are
     kept, so UTF-8 text stays readable.

     The result holds none of & < > " ' ` and no end tag or "<!--", so it can
     go into a `script` element as text, or into an event-handler attribute,
     and stays the same string either way. It is not JSON: JSON has no \x. *)
  val jsString : string -> string

  (* The body of a CSS string, without the quotes. Every ASCII character other
     than a letter or digit becomes a backslash, its code in hex and a space
     (CSS Syntax Module Level 3, 4.3.7 "Consume an escaped code point": the
     space ends the escape and is not part of the string). NUL becomes
     "\fffd ", as a CSS parser would read it. Bytes above 127 are kept.

     The result holds no quote, backslash-newline, '<' or '/', so it cannot end
     the string, the declaration or a `style` element. It is for strings only
     (`content: "..."`, `[data-x="..."]`, `url("...")`), not for property names
     or values outside quotes. *)
  val cssString : string -> string
end
