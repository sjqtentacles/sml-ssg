(* html.sig

   A small HTML AST with safe-by-default rendering. Text and attribute values
   are escaped automatically, so data in them cannot become markup; the only way
   to emit unescaped markup is the explicit `raw` node.

   Escaping does not judge what an attribute or a script means. `render` writes
   `href="javascript:..."`, `onclick`, `style` and `srcdoc` as given, and the
   text of a `script` or `style` element is code. For trees built from outside
   data use `renderStrict` (or `renderWith`), which leaves such attributes out,
   and `lint`, which lists them.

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

  (* ---- Element kinds --------------------------------------------------

     Both ignore case, like the renderer. *)

  (* The 14 void elements (WHATWG HTML 13.1.2 "Elements"): area base br col
     embed hr img input link meta param source track wbr. They have no end tag
     and the renderer does not write their children. *)
  val isVoid    : string -> bool
  (* script style xmp iframe noembed noframes: a browser takes their text
     literally, without decoding entities. *)
  val isRawText : string -> bool

  (* ---- More constructors ---------------------------------------------- *)

  (* A node that renders as nothing. *)
  val nothing : node
  (* `when c n` is `n` if `c` holds, else `nothing`. *)
  val when    : bool -> node -> node

  (* True if the text can be the inside of a comment (WHATWG HTML 13.1.6
     "Comments"): it does not start with ">" or "->", does not contain "<!--",
     "-->" or "--!>", and does not end with "<!-". *)
  val isValidComment : string -> bool
  (* "<!--" ^ s ^ "-->" as a `Raw` node. Raises Invalid, when it is called,
     if the text fails isValidComment. Comment text is not escaped: a browser
     does not decode entities in a comment. *)
  val comment : string -> node

  (* A whole page: the doctype, <html lang>, and a <head> that starts with
     <meta charset="utf-8"> and <title>, then `head`, then <body>. An empty
     `lang` leaves the attribute out. Rendered as by `render`. *)
  val page : {lang : string, title : string, head : node list, body : node list} -> string

  (* ---- Rendering under a policy ---------------------------------------

     `render` escapes, but writes every attribute it is given. The functions
     here also leave out attributes that would make a browser run or load
     something the policy does not allow:

       - event handlers, i.e. every name that starts with "on", and `srcdoc`,
         unless `allowHandlers`;
       - `style`, unless `allowStyle`;
       - URL attributes whose scheme is not in `urlSchemes` (see
         Escape.isSafeUrl; relative URLs always pass): href src action
         formaction poster cite data background manifest longdesc codebase
         lowsrc dynsrc xlink:href xml:base, every URL of srcset and
         imagesrcset, and every URL of the space-separated ping;
       - a second attribute of the same name (a browser keeps the first).

     Names are compared without regard to case. Unlike `render`, these accept
     the wider attribute names of Escape.isAttrName ("xlink:href", "@click").
     Framework attributes such as "@click" and "v-on:click" are not handlers to
     a browser and are written.

     What they do not do: judge the text of a `script` or `style` element, the
     contents of a `Raw` node, where an allowed URL points (an https `script
     src` is still a script), `meta http-equiv="refresh"`, or the SVG animation
     attributes (`to`, `values`, `from`, `by`) that can set an `href`. They are
     a filter on attributes, not a sanitizer for untrusted trees: for that, use
     an allow-list of tags and attributes. *)

  type policy = { urlSchemes : string list, allowHandlers : bool, allowStyle : bool }

  (* Escape.defaultUrlSchemes (http, https, mailto, tel), no handlers, no style. *)
  val strict : policy

  val renderWith     : policy -> node -> string
  val renderListWith : policy -> node list -> string
  (* renderWith strict *)
  val renderStrict   : node -> string

  (* `renderTo sink node` passes the pieces of `render node` to `sink` in
     order, without building the whole string. If Invalid is raised, the
     pieces before the bad tag have already been passed on. *)
  val renderTo : (string -> unit) -> node -> unit

  (* ---- Finding what a renderer drops or changes ----------------------- *)

  datatype issue =
      BadTag of string                 (* tag: the renderers raise Invalid *)
    | BadAttrName of string * string   (* tag, name: attribute left out *)
    | VoidWithChildren of string       (* tag: children left out *)
    | DuplicateAttr of string * string (* tag, name: a browser ignores this one *)
    | RawTextBreakout of string        (* tag: its text could not be written
                                          literally and was escaped, so a
                                          browser shows or runs the entities.
                                          Reported once for the element's own
                                          text and once for each element below
                                          it whose text is escaped. *)
    | UnsafeUrl of string * string     (* attribute name, URL *)
    | ActiveAttr of string * string    (* tag, name: on*, srcdoc or style *)

  (* The issues of a tree, in document order; [] means `render` writes it all.
     It never raises. BadTag, BadAttrName, VoidWithChildren and RawTextBreakout
     say what `render` rejects, drops or changes. DuplicateAttr, UnsafeUrl and
     ActiveAttr are warnings: `render` writes those attributes as given, and
     they are judged as under `strict`. Children of a void element and the
     contents of `Raw` nodes are not looked at. *)
  val lint : node -> issue list

  (* The same for `renderWith policy`: attribute names are judged by
     Escape.isAttrName, and each DuplicateAttr, UnsafeUrl and ActiveAttr is an
     attribute that renderer leaves out. A duplicate of an attribute that was
     itself left out is not reported, since it is the one that gets written. *)
  val lintWith : policy -> node -> issue list

  (* One line of English, e.g. "<br>: a void element cannot have children" or
     "attribute href has an unsafe URL: javascript:alert(1)" (UnsafeUrl carries
     no tag, so its line names none). *)
  val issueToString : issue -> string

  (* ---- Reading and editing trees --------------------------------------

     Tag, attribute and id lookups ignore case in the names, not in the
     values. `node` is an equality type, so trees compare with `=`. *)

  (* Rebuild a tree bottom-up: children first, then `f` on the node. *)
  val transform : (node -> node) -> node -> node
  (* Fold over a node and its descendants in document order (pre-order). *)
  val foldNodes : (node * 'a -> 'a) -> 'a -> node -> 'a
  (* The first node, or all nodes, in document order that satisfy the test;
     the root itself is a candidate. *)
  val findNode  : (node -> bool) -> node -> node option
  val findAll   : (node -> bool) -> node -> node list
  val byTag     : string -> node -> node list
  val byId      : string -> node -> node option
  val byClass   : string -> node -> node list
  (* All `Text` below the node, concatenated and unescaped. `Raw` is skipped. *)
  val innerText : node -> string

  (* The attribute functions return NONE, false or the node unchanged for
     `Text` and `Raw`. *)
  val getAttr    : string -> node -> string option   (* the first of that name *)
  val hasAttr    : string -> node -> bool
  (* Replace the value of the first attribute of that name and remove any
     later ones, or add the attribute at the end. *)
  val setAttr    : string * string -> node -> node
  val removeAttr : string -> node -> node
  (* `class` as a set of names separated by white space. addClass adds at the
     end unless present; removeClass removes every occurrence and removes the
     attribute when no name is left. An empty name or one with white space
     changes nothing. *)
  val classes     : node -> string list
  val hasClass    : string -> node -> bool
  val addClass    : string -> node -> node
  val removeClass : string -> node -> node
end
