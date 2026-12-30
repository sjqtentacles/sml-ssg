(* html.sig

   A small HTML AST with safe-by-default rendering. Text and attribute values
   are escaped automatically, so data in them cannot become markup; the only way
   to emit unescaped markup is the explicit `raw` node.

   Escaping does not judge what an attribute or a script means. `render` writes
   `href="javascript:..."`, `onclick`, `style` and `srcdoc` as given, and the
   text of a `script` or `style` element is code. Check such values yourself
   before you build them from outside data.

   Void elements (br, img, input, ...) render as self-contained start tags
   with no closing tag (HTML5 13.1.2). *)

signature HTML =
sig
  datatype node =
      Text of string                          (* escaped text content *)
    | Raw of string                            (* trusted, emitted verbatim *)
    | Element of
        { tag : string
        , attrs : (string * string) list       (* values escaped on render *)
        , children : node list }

  (* Raised by the render functions for an invalid tag name. *)
  exception Invalid of string

  (* True if the renderer accepts the tag name: an ASCII letter, then letters,
     digits, '-', '.', '_', ':' or non-ASCII bytes. *)
  val isValidTag : string -> bool

  (* Convenience constructors. *)
  val text    : string -> node
  val raw     : string -> node
  val el      : string -> (string * string) list -> node list -> node
  (* Void/self-closing element (no children). *)
  val void    : string -> (string * string) list -> node

  (* Render a node (or a list / full document) to a string.

     Browsers do not decode entities in script, style, xmp, iframe, noembed and
     noframes, so `Text` directly inside those is written unescaped. Where that
     could turn it into markup it is escaped as usual, and a browser then shows
     the entities. This is so for text with the element's end tag ("</script")
     or, in a script, "<!--"; for a raw text element with element children; inside
     svg, math, select, noscript, title, textarea or another raw text element;
     in a template with a col child; and from a frameset on.

     This only keeps text from becoming markup. Text in a script is still code:
     quotes in it are not escaped.

     A newline at the start of the text of pre, textarea or listing is written
     twice, because a browser drops the first one. *)
  val render     : node -> string
  val renderList : node list -> string
  (* Prepend "<!DOCTYPE html>\n" before the rendered root. *)
  val document   : node -> string
end
