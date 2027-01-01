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

  type policy = { urlSchemes : string list, allowHandlers : bool, allowStyle : bool }

  datatype issue =
      BadTag of string
    | BadAttrName of string * string
    | VoidWithChildren of string
    | DuplicateAttr of string * string
    | RawTextBreakout of string
    | UnsafeUrl of string * string
    | ActiveAttr of string * string

  val strict : policy =
    { urlSchemes = Escape.defaultUrlSchemes, allowHandlers = false, allowStyle = false }

  fun lower s = String.map Char.toLower s

  fun text s = Text s
  fun raw s = Raw s
  fun el tag attrs children = Element { tag = tag, attrs = attrs, children = children }
  fun void tag attrs = Element { tag = tag, attrs = attrs, children = [] }

  (* HTML5 void elements: no closing tag, ignore any children. *)
  fun isVoid tag =
    case lower tag of
        "area" => true | "base" => true | "br" => true | "col" => true
      | "embed" => true | "hr" => true | "img" => true | "input" => true
      | "link" => true | "meta" => true | "param" => true | "source" => true
      | "track" => true | "wbr" => true | _ => false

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
    case lower tag of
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

  (* ---- Attributes ----------------------------------------------------- *)

  (* Attributes whose value is one URL. `data` is one only on <object>, and a
     few of these are obsolete, but a browser that honours them follows them. *)
  fun isUrlAttr name =
    case name of
        "href" => true | "src" => true | "action" => true | "formaction" => true
      | "poster" => true | "cite" => true | "data" => true | "background" => true
      | "manifest" => true | "longdesc" => true | "codebase" => true
      | "lowsrc" => true | "dynsrc" => true | "xlink:href" => true
      | "xml:base" => true
      | _ => false

  (* Why `renderWith policy` leaves an attribute out, if it does. *)
  fun attrIssue ({ urlSchemes, allowHandlers, allowStyle } : policy) (tag, name, value) =
    let
      val n = lower name
      fun firstUnsafe urls =
        case List.find (fn u => not (Escape.isSafeUrl urlSchemes u)) urls of
            SOME u => SOME (UnsafeUrl (name, u))
          | NONE => NONE
    in
      if (size n > 2 andalso String.isPrefix "on" n) orelse n = "srcdoc"
      then (if allowHandlers then NONE else SOME (ActiveAttr (tag, name)))
      else if n = "style"
      then (if allowStyle then NONE else SOME (ActiveAttr (tag, name)))
      else if n = "srcset" orelse n = "imagesrcset"
      then firstUnsafe (Escape.srcsetUrls value)
      else if n = "ping"
      then firstUnsafe (String.tokens Char.isSpace value)
      else if isUrlAttr n
      then firstUnsafe [value]
      else NONE
    end

  (* A stable merge sort. The merge is a loop, so long lists do not use the
     stack. *)
  fun sortStable cmp xs =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (xs as x :: xs', ys as y :: ys', acc) =
            if cmp (y, x) = LESS then merge (xs, ys', y :: acc)
            else merge (xs', ys, x :: acc)
      fun sort ([], _) = []
        | sort ([x], _) = [x]
        | sort (xs, len) =
            let val half = len div 2
            in
              merge (sort (List.take (xs, half), half),
                     sort (List.drop (xs, half), len - half), [])
            end
    in
      sort (xs, List.length xs)
    end

  (* How to walk a tree.
     put:    where the output goes.
     policy: NONE writes every attribute with a safe name, as `render` does.
     report: SOME makes the walk a lint: problems are reported, nothing raises. *)
  type walk =
    { put : string -> unit, policy : policy option, report : (issue -> unit) option }

  fun emitAttrs ({ put, policy, report } : walk) tag attrs =
    let
      fun write (name, value) =
        (put " "; put name; put "=\""; put (Escape.attr value); put "\"")
    in
      case (policy, report) of
          (NONE, NONE) =>
            (* drop unsafe attribute names rather than emit injection *)
            List.app (fn (a as (name, _)) =>
                        if Escape.isSafeAttrName name then write a else ()) attrs
        | _ =>
            let
              fun say issue = case report of SOME f => f issue | NONE => ()
              val nameOk = case policy of NONE => Escape.isSafeAttrName
                                        | SOME _ => Escape.isAttrName
              val judge = attrIssue (getOpt (policy, strict))
              (* NONE: the name is bad. SOME: the lower-cased name and why the
                 policy would leave the attribute out, if it would. *)
              val judged =
                List.map (fn (name, value) =>
                            if nameOk name
                            then SOME (lower name, judge (tag, name, value))
                            else NONE) attrs
              (* An attribute is a duplicate when an earlier one of the same
                 name counts, i.e. is written: under a policy that is one the
                 policy does not leave out, otherwise any. The names are
                 sorted to find these, so the cost is n log n in the number
                 of attributes, not n squared. *)
              val dup = Array.array (List.length attrs, false)
              fun keyed (_, [], acc) = List.rev acc
                | keyed (i, NONE :: rest, acc) = keyed (i + 1, rest, acc)
                | keyed (i, SOME (n, issue) :: rest, acc) =
                    keyed (i + 1, rest,
                           (n, i, not (isSome policy andalso isSome issue)) :: acc)
              (* current: the name of the run being read; had: it has an
                 attribute that counts *)
              fun mark (_, _, []) = ()
                | mark (current, had, (n : string, i, counts) :: rest) =
                    let val had = current = SOME n andalso had
                    in
                      Array.update (dup, i, had);
                      mark (SOME n, had orelse counts, rest)
                    end
              val () =
                case keyed (0, judged, []) of
                    [] => ()
                  | [_] => ()
                  | keys => mark (NONE, false,
                                  sortStable (fn ((a, _, _), (b, _, _)) => String.compare (a, b)) keys)
              fun go (_, [], _) = ()
                | go (i, (a as (name, _)) :: rest, j :: judged) =
                    ( case j of
                          NONE => say (BadAttrName (tag, name))
                        | SOME (_, issue) =>
                            let
                              val isDup = Array.sub (dup, i)
                              val () = if isDup then say (DuplicateAttr (tag, name)) else ()
                              val () = case issue of SOME x => say x | NONE => ()
                              val keep = case policy of
                                             NONE => true
                                           | SOME _ => not isDup andalso not (isSome issue)
                            in
                              if keep then write a else ()
                            end
                    ; go (i + 1, rest, judged) )
                | go (_, _ :: _, []) = ()
            in
              go (0, attrs, judged)
            end
    end

  fun hasSpecial s = CharVector.exists (fn c => Char.contains "&<>\"'" c) s

  (* nested: some ancestor changes how script and style are parsed.
     framed: a frameset came before, after which a parser ignores most tags.
     inRaw:  the nearest enclosing raw text element's tag, as written; only a
             lint uses it. *)
  fun emit (w as { put, report, ... } : walk) framed nested inRaw node =
    case node of
        Text s => put (Escape.text s)
      | Raw s => put s
      | Element { tag, attrs, children } =>
          let
            val name = lower tag
            fun say issue = case report of SOME f => f issue | NONE => ()
            val () = if isValidTag tag then ()
                     else (case report of
                               SOME f => f (BadTag tag)
                             | NONE => raise Invalid ("tag name: " ^ tag))
            val () = if name = "frameset" then framed := true else ()
            (* adjacent text nodes are checked as one, since they are read as one *)
            fun emitRawText [] = ()
              | emitRawText (nodes as Text _ :: _) =
                  let
                    val (s, rest) = splitTexts nodes []
                    val out = rawText name s
                  in
                    if isSome report andalso out <> s then say (RawTextBreakout tag) else ();
                    put out; emitRawText rest
                  end
              | emitRawText (node :: rest) = (emit w framed true (SOME tag) node; emitRawText rest)
            (* a child element's end tag might end this element before its text *)
            val literal = isRawText name andalso not nested andalso not (!framed)
                          andalso not (List.exists isElement children)
            fun escapedText (Text s) = hasSpecial s
              | escapedText _ = false
          in
            put "<";
            put tag;
            emitAttrs w tag attrs;
            put ">";
            if isVoid tag
            then (if null children then () else say (VoidWithChildren tag))
            else
              ( if dropsNewline name andalso startsWithNewline children
                then put "\n" else ()
              ; if literal then emitRawText children
                else
                  ( if isSome report andalso List.exists escapedText children
                    then (if isRawText name then say (RawTextBreakout tag)
                          else (* an element inside a raw text element: its
                                  escaped text is read there as it is written *)
                            case inRaw of SOME outer => say (RawTextBreakout outer)
                                        | NONE => ())
                    else ()
                  ; List.app (emit w framed (nested orelse changesParsing (name, children))
                                   (if isRawText name then SOME tag else inRaw))
                             children )
              ; put "</"
              ; put tag
              ; put ">" )
          end

  fun walkList (w : walk) nodes = List.app (emit w (ref false) false NONE) nodes

  fun renderList nodes =
    Buffer.build (fn b =>
      walkList { put = Buffer.addString b, policy = NONE, report = NONE } nodes)
  fun render node = renderList [node]
  fun document node = "<!DOCTYPE html>\n" ^ render node

  fun renderListWith policy nodes =
    Buffer.build (fn b =>
      walkList { put = Buffer.addString b, policy = SOME policy, report = NONE } nodes)
  fun renderWith policy node = renderListWith policy [node]
  val renderStrict = renderWith strict

  fun renderTo sink node = walkList { put = sink, policy = NONE, report = NONE } [node]

  (* ---- Lint ----------------------------------------------------------- *)

  fun lintBy policy node =
    let
      val found = ref []
    in
      walkList { put = fn _ => (), policy = policy
               , report = SOME (fn i => found := i :: !found) } [node];
      List.rev (!found)
    end

  fun lint node = lintBy NONE node
  fun lintWith policy node = lintBy (SOME policy) node

  fun issueToString issue =
    case issue of
        BadTag tag => "invalid tag name: " ^ tag
      | BadAttrName (tag, name) => "<" ^ tag ^ ">: attribute left out, bad name: " ^ name
      | VoidWithChildren tag => "<" ^ tag ^ ">: a void element cannot have children"
      | DuplicateAttr (tag, name) => "<" ^ tag ^ ">: duplicate attribute " ^ name
      | RawTextBreakout tag => "<" ^ tag ^ ">: text could not be written literally and was escaped"
      | UnsafeUrl (name, url) => "attribute " ^ name ^ " has an unsafe URL: " ^ url
      | ActiveAttr (tag, name) => "<" ^ tag ^ ">: attribute " ^ name ^ " can run script or style"

  (* ---- More constructors ---------------------------------------------- *)

  val nothing = Text ""
  fun when c node = if c then node else nothing

  fun isValidComment s =
    not (String.isPrefix ">" s) andalso not (String.isPrefix "->" s)
    andalso not (String.isSubstring "<!--" s)
    andalso not (String.isSubstring "-->" s)
    andalso not (String.isSubstring "--!>" s)
    andalso not (String.isSuffix "<!-" s)

  fun comment s =
    if isValidComment s then Raw ("<!--" ^ s ^ "-->")
    else raise Invalid ("comment: " ^ s)

  fun page { lang, title, head, body } =
    document
      (el "html" (if lang = "" then [] else [("lang", lang)])
         [ el "head" []
             (void "meta" [("charset", "utf-8")] :: el "title" [] [Text title] :: head)
         , el "body" [] body ])

  (* ---- Reading and editing trees -------------------------------------- *)

  fun transform f node =
    case node of
        Element { tag, attrs, children } =>
          f (Element { tag = tag, attrs = attrs, children = List.map (transform f) children })
      | _ => f node

  fun foldNodes f acc node =
    let val acc = f (node, acc)
    in
      case node of
          Element { children, ... } => List.foldl (fn (c, a) => foldNodes f a c) acc children
        | _ => acc
    end

  fun findNode p node =
    if p node then SOME node
    else
      case node of
          Element { children, ... } =>
            let
              fun first [] = NONE
                | first (c :: rest) =
                    (case findNode p c of NONE => first rest | found => found)
            in first children end
        | _ => NONE

  fun findAll p node =
    List.rev (foldNodes (fn (n, acc) => if p n then n :: acc else acc) [] node)

  fun innerText node =
    String.concat
      (List.rev (foldNodes (fn (Text s, acc) => s :: acc | (_, acc) => acc) [] node))

  fun attrsOf (Element { attrs, ... }) = attrs
    | attrsOf _ = []

  fun getAttr name node =
    let val n = lower name
    in
      case List.find (fn (k, _) => lower k = n) (attrsOf node) of
          SOME (_, v) => SOME v
        | NONE => NONE
    end

  fun hasAttr name node = isSome (getAttr name node)

  fun withAttrs f node =
    case node of
        Element { tag, attrs, children } =>
          Element { tag = tag, attrs = f attrs, children = children }
      | _ => node

  fun removeAttr name node =
    let val n = lower name
    in withAttrs (List.filter (fn (k, _) => lower k <> n)) node end

  fun setAttr (name, value) node =
    let
      val n = lower name
      fun go (_, []) = []
        | go (done, (a as (k, _)) :: rest) =
            if lower k <> n then a :: go (done, rest)
            else if done then go (done, rest)
            else (k, value) :: go (true, rest)
    in
      withAttrs (fn attrs =>
                   if List.exists (fn (k, _) => lower k = n) attrs
                   then go (false, attrs) else attrs @ [(name, value)]) node
    end

  fun classes node =
    case getAttr "class" node of
        SOME v => String.tokens Char.isSpace v
      | NONE => []

  fun isClassName c = c <> "" andalso not (CharVector.exists Char.isSpace c)

  fun hasClass c node = List.exists (fn x => x = c) (classes node)

  fun addClass c node =
    case node of
        Element _ =>
          if not (isClassName c) orelse hasClass c node then node
          else setAttr ("class", String.concatWith " " (classes node @ [c])) node
      | _ => node

  fun removeClass c node =
    if not (hasClass c node) then node
    else
      case List.filter (fn x => x <> c) (classes node) of
          [] => removeAttr "class" node
        | left => setAttr ("class", String.concatWith " " left) node

  fun isTag name =
    let val n = lower name
    in fn Element { tag, ... } => lower tag = n | _ => false end

  fun byTag name node = findAll (isTag name) node
  fun byId id node = findNode (fn n => getAttr "id" n = SOME id) node
  fun byClass c node = findAll (hasClass c) node
end
