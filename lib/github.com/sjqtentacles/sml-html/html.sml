(* html.sml -- HTML AST + safe rendering, building output via sml-buffer. *)

structure Html :> HTML =
struct
  datatype node =
      Text of string
    | Raw of string
    | Element of
        { tag : string
        , attrs : (string * string) list
        , children : node list }

  exception Invalid of string

  fun text s = Text s
  fun raw s = Raw s
  fun el tag attrs children = Element { tag = tag, attrs = attrs, children = children }
  fun void tag attrs = Element { tag = tag, attrs = attrs, children = [] }

  (* HTML5 void elements: no closing tag, ignore any children. *)
  fun isVoid tag =
    case String.map Char.toLower tag of
        "area" => true | "base" => true | "br" => true | "col" => true
      | "embed" => true | "hr" => true | "img" => true | "input" => true
      | "link" => true | "meta" => true | "param" => true | "source" => true
      | "track" => true | "wbr" => true | _ => false

  fun addAttr b (name, value) =
    if Escape.isSafeAttrName name
    then ( Buffer.addChar b #" "
         ; Buffer.addString b name
         ; Buffer.addString b "=\""
         ; Buffer.addString b (Escape.attr value)
         ; Buffer.addChar b #"\"" )
    else ()   (* drop unsafe attribute names rather than emit injection *)

  (* The name starts with a letter, and nothing in it can end the tag early.
     Bytes above 127 are the UTF-8 of non-ASCII custom element names. *)
  fun isValidTag tag =
    let
      fun ok c = Char.isAlphaNum c orelse Char.contains "-._:" c orelse c >= #"\128"
    in
      tag <> "" andalso Char.isAlpha (String.sub (tag, 0))
      andalso CharVector.all ok tag
    end

  (* Elements whose text a browser takes literally, without decoding entities. *)
  fun isRawText tag =
    case tag of
        "script" => true | "style" => true | "xmp" => true | "iframe" => true
      | "noembed" => true | "noframes" => true | _ => false

  fun isElement (Element _) = true
    | isElement _ = false

  fun isCol (Element { tag, ... }) = String.map Char.toLower tag = "col"
    | isCol _ = false

  (* Below these, a browser may not read a <script> or <style> as raw text, or
     may end the outer element inside it, so text stays escaped there. A <col>
     makes a parser ignore every other tag in the same <template>. *)
  fun changesParsing (tag, children) =
    isRawText tag orelse
    (case tag of
         "svg" => true | "math" => true | "select" => true | "noscript" => true
       | "title" => true | "textarea" => true | "plaintext" => true
       | "template" => List.exists isCol children
       | _ => false)

  (* A parser drops one newline right after these start tags. *)
  fun dropsNewline tag =
    case tag of
        "pre" => true | "textarea" => true | "listing" => true | _ => false

  fun startsWithNewline (Text "" :: rest) = startsWithNewline rest
    | startsWithNewline (Raw "" :: rest) = startsWithNewline rest
    | startsWithNewline (Text s :: _) =
        String.sub (s, 0) = #"\n" orelse String.sub (s, 0) = #"\r"
    | startsWithNewline _ = false

  (* Text for a raw text element. Its end tag cannot be written there, nor can
     "<!--" in a script, which can hide the end tag that follows. Text with
     either is escaped: the browser shows the entities, but it stays text. *)
  fun rawText tag s =
    if String.isSubstring ("</" ^ tag) (String.map Char.toLower s)
       orelse (tag = "script" andalso String.isSubstring "<!--" s)
    then Escape.text s
    else s

  (* The text nodes at the front of a list, and the nodes after them. *)
  fun splitTexts (Text s :: rest) acc = splitTexts rest (s :: acc)
    | splitTexts rest acc = (String.concat (List.rev acc), rest)

  (* nested: some ancestor changes how script and style are parsed.
     framed: a frameset came before, after which a parser ignores most tags. *)
  fun emit b framed nested node =
    case node of
        Text s => Buffer.addString b (Escape.text s)
      | Raw s => Buffer.addString b s
      | Element { tag, attrs, children } =>
          let
            val name = String.map Char.toLower tag
            val () = if isValidTag tag then () else raise Invalid ("tag name: " ^ tag)
            val () = if name = "frameset" then framed := true else ()
            (* adjacent text nodes are checked as one, since they are read as one *)
            fun emitRawText [] = ()
              | emitRawText (nodes as Text _ :: _) =
                  let val (s, rest) = splitTexts nodes []
                  in Buffer.addString b (rawText name s); emitRawText rest end
              | emitRawText (node :: rest) = (emit b framed true node; emitRawText rest)
            (* a child element's end tag might end this element before its text *)
            val literal = isRawText name andalso not nested andalso not (!framed)
                          andalso not (List.exists isElement children)
          in
            Buffer.addChar b #"<";
            Buffer.addString b tag;
            List.app (addAttr b) attrs;
            Buffer.addChar b #">";
            if isVoid tag then ()
            else
              ( if dropsNewline name andalso startsWithNewline children
                then Buffer.addChar b #"\n" else ()
              ; if literal then emitRawText children
                else List.app (emit b framed (nested orelse changesParsing (name, children)))
                              children
              ; Buffer.addString b "</"
              ; Buffer.addString b tag
              ; Buffer.addChar b #">" )
          end

  fun renderList nodes =
    Buffer.build (fn b => List.app (emit b (ref false) false) nodes)
  fun render node = renderList [node]
  fun document node = "<!DOCTYPE html>\n" ^ render node
end
