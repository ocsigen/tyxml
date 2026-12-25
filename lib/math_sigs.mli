(* TyXML
 * http://www.ocsigen.org/tyxml
 * Copyright (C) 2011 Pierre Chambart, Grégoire Henry
 * Copyright (C) 2026 Guillaume Huysmans
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 51 Franklin Street, Suite 500, Boston, MA 02110-1301, USA.
*)

(** MathML signatures for the functorial interface. *)

(** Signature of a minimal HTML module. *)
module type H = sig
  type +'a elt
  module Xml : Xml_sigs.T
  val tot : Xml.elt -> 'a elt
  val toeltl : ('a elt) Xml.list_wrap -> Xml.elt Xml.list_wrap
end

(** Signature of typesafe constructors for MathML expressions. *)
module type T = sig
  (** MathML elements.

      Element constructors are in section {!elements}. Most elements constructors
      are either {{!nullary}nullary}, {{!unary}unary} or {{!star}star},
      depending on the number of children they accept.
      Children are usually given as a list of elements.
      {{!txt}txt} is used for text.

      The type variable ['a] is used to track the element's type. This
      allows the OCaml typechecker to check MathML validity.

      Note that the concrete implementation of this type can vary.
      See {!Xml} for details.
  *)
  type +'a elt

  (** A complete MathML expression. *)
  type doc = [ `Math ] elt

  (** MathML attributes

      Attribute constructors are in section {!attributes} and their name starts
      with [a_]. Attributes are given to elements with the [~a] optional argument.

      Similarly to {{!elt}elt}, attributes use the OCaml type system to enforce
      MathML validity.
  *)
  type +'a attrib

  (** Underlying XML data-structure

      The type variables in {!elt} and {!attrib} are know as {i phantom types}.
      The implementation, defined here, is actually monomorphic.

      In particular, tyxml doesn't impose any overhead over the underlying
      representation. The {!tot} and {!toelt} functions allows to convert
      between the typed and the untyped representation without any cost.

      Note that some implementation may not be iterable or printable, such as the
      Dom representation exposed by js_of_ocaml.
  *)
  module Xml : Xml_sigs.T

  (** [wrap] is a container for elements and values.

      In most cases, ['a wrap = 'a]. For [R] modules (in eliom or js_of_ocaml),
      It will be {!React.S.t}.
  *)
  type 'a wrap = 'a Xml.W.t

  (** [list_wrap] is a containre for list of elements.

      In most cases, ['a list_wrap = 'a list]. For [R] modules (in eliom or js_of_ocaml),
      It will be {!ReactiveData.RList.t}.
  *)
  type 'a list_wrap = 'a Xml.W.tlist

  (** A nullary element is an element that doesn't have any children. *)
  type ('a, 'b) nullary = ?a: (('a attrib) list) -> unit -> 'b elt

  (** A unary element is an element that has exactly one child. *)
  type ('a, 'b, 'c) unary = ?a: (('a attrib) list) -> 'b elt wrap -> 'c elt

  (** A binary element is an element that has exactly two children. *)
  type ('a, 'b, 'c, 'd) binary =
    ?a: (('a attrib) list) -> 'b elt wrap -> 'c elt wrap -> 'd elt

  (** A ternary element is an element that has exactly three children. *)
  type ('a, 'b, 'c, 'd, 'e) ternary =
    ?a: (('a attrib) list) ->
    'b elt wrap -> 'c elt wrap -> 'd elt wrap -> 'e elt

  (** A star element is an element that has any number of children, including zero. *)
  type ('a, 'b, 'c) star =
    ?a: (('a attrib) list) -> ('b elt) list_wrap -> 'c elt

  (** Associated HTML module *)
  module Html : H with module Xml := Xml

  (** Various information about MathML, such as the doctype, ... *)
  module Info : Xml_sigs.Info

  (** {2:attributes Attributes } *)
  open Math_types

  val a_displaystyle : bool wrap -> [> `DisplayStyle] attrib
  val a_mathsize : length wrap -> [> `MathSize] attrib
  val a_mathbackground : [< bg] wrap -> [> `MathBackground] attrib
  val a_mathcolor : [< fg] wrap -> [> `MathColor] attrib
  val a_encoding : string wrap -> [> `Encoding] attrib
  val a_mathvariant : [< math_variant] wrap -> [> `MathVariant] attrib
  val a_form : [< `Infix | `Prefix | `Postfix] wrap -> [> `Form] attrib
  val a_fence : bool wrap -> [> `Fence] attrib
  val a_separator : bool wrap -> [> `Separator] attrib
  val a_lspace : length wrap -> [> `Lspace] attrib
  val a_rspace : length wrap -> [> `Rspace] attrib
  val a_maxsize : length wrap -> [> `MaxSize] attrib
  val a_minsize : length wrap -> [> `MinSize] attrib
  val a_stretchy : bool wrap -> [> `Stretchy] attrib
  val a_symmetric : bool wrap -> [> `Symmetric] attrib
  val a_largeop : bool wrap -> [> `LargeOp] attrib
  val a_movablelimits : bool wrap -> [> `MovableLimits] attrib
  val a_height : length wrap -> [> `Height] attrib
  val a_depth : length wrap -> [> `Depth] attrib
  val a_width : length wrap -> [> `Width] attrib
  val a_linethickness : length wrap -> [> `LineThickness] attrib
  val a_voffset : length wrap -> [> `Voffset] attrib
  val a_accentunder : bool wrap -> [> `AccentUnder] attrib
  val a_align : [< `Left | `Right | `Center] wrap -> [> `Align] attrib
  val a_accent : bool wrap -> [> `Accent] attrib
  val a_columnspan : int wrap -> [> `ColumnSpan] attrib
  val a_rowspan : int wrap -> [> `RowSpan] attrib
  val a_actiontype : [< actiontype] wrap -> [> `ActionType] attrib
  val a_display : [< `Block | `Inline] wrap -> [> `Display] attrib
  val a_alttext : string wrap -> [> `AltText] attrib

  val a_selection : int wrap -> [> `Selection] attrib (** child index >= 1 *)

  val a_scriptlevel : [< scriptlevel] wrap -> [> `ScriptLevel] attrib
  (** relative or absolute level; the latter must be positive (runtime check) *)

  (** Global Attributes *)

  val a_autofocus : unit -> [> | `Autofocus ] attrib
  (** Requests that the element be focused as soon as the document is
      loaded. *)

  val a_class : spacestrings wrap -> [> | `Class ] attrib

  val a_user_data : string -> string wrap -> [> | `User_data] attrib

  val a_dir : [< `Ltr | `Rtl] wrap -> [> `Dir] attrib

  val a_id : string wrap -> [> | `Id ] attrib

  val a_style : string wrap -> [> | `Style ] attrib

  val a_tabindex : int wrap -> [> | `TabIndex ] attrib
  (** Position of the element in the tabbing order. *)

  val a_nonce : string wrap -> [> `Nonce] attrib

  (** {2 Events}

      {3 Javascript global events}

      MathML reuses the event handler content attributes of HTML;
      these apply to every MathML element. *)

  val a_onabort : Xml.event_handler  -> [> | `OnAbort ] attrib
  val a_onauxclick : Xml.mouse_event_handler -> [> | `OnAuxClick ] attrib
  val a_onblur : Xml.event_handler -> [> | `OnBlur ] attrib
  val a_onerror : Xml.event_handler  -> [> | `OnError ] attrib
  val a_onfocus : Xml.event_handler -> [> | `OnFocus ] attrib
  val a_oncancel : Xml.event_handler -> [> | `OnCancel ] attrib
  val a_oncanplay : Xml.event_handler -> [> | `OnCanPlay ] attrib
  val a_oncanplaythrough :
    Xml.event_handler -> [> | `OnCanPlayThrough ] attrib
  val a_onchange : Xml.event_handler -> [> | `OnChange ] attrib
  val a_onclick : Xml.mouse_event_handler  -> [> | `OnClick ] attrib
  val a_onclose : Xml.event_handler -> [> | `OnClose ] attrib
  val a_oncontextmenu :
    Xml.mouse_event_handler -> [> | `OnContextMenu ] attrib
  val a_oncuechange : Xml.event_handler -> [> | `OnCueChange ] attrib
  val a_ondblclick : Xml.mouse_event_handler -> [> | `OnDblClick ] attrib
  val a_ondrag : Xml.mouse_event_handler -> [> | `OnDrag ] attrib
  val a_ondragend : Xml.mouse_event_handler -> [> | `OnDragEnd ] attrib
  val a_ondragenter : Xml.mouse_event_handler -> [> | `OnDragEnter ] attrib
  val a_ondragleave : Xml.mouse_event_handler -> [> | `OnDragLeave ] attrib
  val a_ondragover : Xml.mouse_event_handler -> [> | `OnDragOver ] attrib
  val a_ondragstart : Xml.mouse_event_handler -> [> | `OnDragStart ] attrib
  val a_ondrop : Xml.mouse_event_handler -> [> | `OnDrop ] attrib
  val a_ondurationchange :
    Xml.event_handler -> [> | `OnDurationChange ] attrib
  val a_onemptied : Xml.event_handler -> [> | `OnEmptied ] attrib
  val a_onended : Xml.event_handler -> [> | `OnEnded ] attrib
  val a_ongotpointercapture :
    Xml.mouse_event_handler -> [> | `OnGotPointerCapture ] attrib
  val a_oninput : Xml.event_handler -> [> | `OnInput ] attrib
  val a_oninvalid : Xml.event_handler -> [> | `OnInvalid ] attrib
  val a_onkeydown : Xml.keyboard_event_handler -> [> | `OnKeyDown ] attrib
  val a_onkeypress : Xml.keyboard_event_handler -> [> | `OnKeyPress ] attrib
  val a_onkeyup : Xml.keyboard_event_handler -> [> | `OnKeyUp ] attrib
  val a_onloadeddata : Xml.event_handler -> [> | `OnLoadedData ] attrib
  val a_onloadedmetadata :
    Xml.event_handler -> [> | `OnLoadedMetaData ] attrib
  val a_onloadstart : Xml.event_handler -> [> | `OnLoadStart ] attrib
  val a_onlostpointercapture :
    Xml.mouse_event_handler -> [> | `OnLostPointerCapture ] attrib
  val a_onpause : Xml.event_handler -> [> | `OnPause ] attrib
  val a_onplay : Xml.event_handler -> [> | `OnPlay ] attrib
  val a_onplaying : Xml.event_handler -> [> | `OnPlaying ] attrib
  val a_onpointercancel :
    Xml.mouse_event_handler -> [> | `OnPointerCancel ] attrib
  val a_onpointerdown :
    Xml.mouse_event_handler -> [> | `OnPointerDown ] attrib
  val a_onpointerenter :
    Xml.mouse_event_handler -> [> | `OnPointerEnter ] attrib
  val a_onpointerleave :
    Xml.mouse_event_handler -> [> | `OnPointerLeave ] attrib
  val a_onpointermove :
    Xml.mouse_event_handler -> [> | `OnPointerMove ] attrib
  val a_onpointerout : Xml.mouse_event_handler -> [> | `OnPointerOut ] attrib
  val a_onpointerover :
    Xml.mouse_event_handler -> [> | `OnPointerOver ] attrib
  val a_onpointerup : Xml.mouse_event_handler -> [> | `OnPointerUp ] attrib
  val a_onprogress : Xml.event_handler -> [> | `OnProgress ] attrib
  val a_onratechange : Xml.event_handler -> [> | `OnRateChange ] attrib
  val a_onscroll : Xml.event_handler  -> [> | `OnScroll ] attrib
  val a_onseeked : Xml.event_handler -> [> | `OnSeeked ] attrib
  val a_onseeking : Xml.event_handler -> [> | `OnSeeking ] attrib
  val a_onselect : Xml.event_handler -> [> | `OnSelect ] attrib
  val a_onshow : Xml.event_handler -> [> | `OnShow ] attrib
  val a_onstalled : Xml.event_handler -> [> | `OnStalled ] attrib
  val a_onsubmit : Xml.event_handler -> [> | `OnSubmit ] attrib
  val a_onsuspend : Xml.event_handler -> [> | `OnSuspend ] attrib
  val a_ontimeupdate : Xml.event_handler -> [> | `OnTimeUpdate ] attrib
  val a_onvolumechange : Xml.event_handler -> [> | `OnVolumeChange ] attrib
  val a_onwaiting : Xml.event_handler -> [> | `OnWaiting ] attrib

  (** {3 Javascript mouse events} *)

  val a_onmousedown : Xml.mouse_event_handler  -> [> | `OnMouseDown ] attrib
  val a_onmousemove : Xml.mouse_event_handler  -> [> | `OnMouseMove ] attrib
  val a_onmouseout : Xml.mouse_event_handler  -> [> | `OnMouseOut ] attrib
  val a_onmouseover : Xml.mouse_event_handler  -> [> | `OnMouseOver ] attrib
  val a_onmouseup : Xml.mouse_event_handler  -> [> | `OnMouseUp ] attrib
  val a_onwheel : Xml.mouse_event_handler -> [> | `OnWheel ] attrib

  (** {3 Javascript touch events} *)
  val a_ontouchstart : Xml.touch_event_handler -> [> | `OnTouchStart] attrib
  val a_ontouchend : Xml.touch_event_handler -> [> | `OnTouchEnd] attrib
  val a_ontouchmove : Xml.touch_event_handler -> [> | `OnTouchMove] attrib
  val a_ontouchcancel : Xml.touch_event_handler -> [> | `OnTouchCancel] attrib

  (** {2:elements Elements} *)

  val txt : string wrap -> [> | txt] elt

  val math : ([< | math_attr], [< | math_content], [> | math]) star
    [@@reflect.filter_whitespace]

  val semantics :
    ?a:[< semantics_attr] attrib list ->
    [< math_content] elt wrap ->
    [< annotation] elt list_wrap ->
    [> `Semantics] elt

  val annotation : ([< annotation_attr], txt, [> annotation]) unary
  val annotation_xml :
    ?a:[< annotation_attr] attrib list ->
    Xml.elt list_wrap ->
    [> annotation] elt

  val mi : ([< mi_attr], txt, [> `Mi]) unary
  val mn : ([< global_attr], txt, [> `Mn]) unary
  val mo : ([< mo_attr], txt, [> `Mo]) unary
  val mspace : ([< mspace_attr], [> `Mspace]) nullary
  val ms : ([< global_attr], txt, [> `Ms]) unary

  val mtext :
    ?a:[< global_attr] attrib list ->
    [< Html_types.phrasing] Html.elt list_wrap ->
    [> `Mtext] elt

  val mrow : ([< global_attr], [< math_content], [> `Mrow]) star

  val mfrac :
    ([< global_attr | `LineThickness],
     [< math_content], [< math_content],
     [> `Mfrac]) binary

  val msqrt : ([< global_attr], [< math_content], [> `Msqrt]) star
  val mroot :
    ([< global_attr],
     [< math_content], [< math_content],
     [> `Mroot]) binary

  val mstyle : ([< global_attr], [< math_content], [> `Mstyle]) star

  val merror : ([< global_attr], [< math_content], [> `Merror]) star

  val mpadded : ([< mpadded_attr], [< math_content], [> `Mpadded]) star
  val mphantom : ([< global_attr], [< math_content], [> `Mphantom]) star

  val msub :
    ([< global_attr],
     [< math_content], [< math_content],
     [> `Msub]) binary
  val msup :
    ([< global_attr],
     [< math_content], [< math_content],
     [> `Msup]) binary
  val msubsup :
    ([< global_attr],
     [< math_content], [< math_content], [< math_content],
     [> `Msubsup]) ternary
  val munder :
    ([< munder_attr],
     [< math_content], [< math_content],
     [> `Munder]) binary
  val mover :
    ([< mover_attr],
     [< math_content], [< math_content],
     [> `Mover]) binary
  val munderover :
    ([< mover_attr | `AccentUnder],
     [< math_content], [< math_content], [< math_content],
     [> `Munderover]) ternary

  val mprescripts : ([< global_attr], [> `Mprescripts]) nullary
  val mmultiscripts :
    ?a:[< global_attr] attrib list ->
    [< math_content] elt wrap ->
    ([< math_content] elt * [< math_content] elt) list_wrap ->
    ([`Mprescripts] elt *
     ([< math_content] elt * [< math_content] elt) list_wrap) option ->
    [> `Mmultiscripts] elt

  val mtable : ([< global_attr], [`Mtr], [> `Mtable]) star
  val mtr : ([< global_attr], [`Mtd], [> `Mtr]) star
  val mtd : ([< mtd_attr], [< math_content], [> `Mtd]) star

  val maction : ([< maction_attr], [< | math_content], [> `Maction]) star
    (** By default, only the first child is shown. *)

  (** {2 Conversion with untyped representation}

      WARNING: These functions do not ensure HTML or MathML validity! You should
      always explicitly give an appropriate type to the output.
  *)

  (** [of_seq signal] converts the given XML signal into Tyxml elements.
      It can be used with HTML and SVG parsing libraries, such as Markup.
      @raise Xml_stream.Malformed_stream if the stream is malformed.
  *)
  val of_seq : Xml_stream.signal Seq.t -> 'a elt list_wrap

  val tot : Xml.elt -> 'a elt
  val totl : Xml.elt list_wrap -> ('a elt) list_wrap
  val toelt : 'a elt -> Xml.elt
  val toeltl : ('a elt) list_wrap -> Xml.elt list_wrap

  val doc_toelt : doc -> Xml.elt
  val tohtml : doc -> [> `Math] Html.elt

  val to_xmlattribs : ('a attrib) list -> Xml.attrib list
  val to_attrib : Xml.attrib -> 'a attrib

  (** Unsafe features.

      Using this module can break
      MathML validity and may introduce security problems like
      code injection.
      Use it with care.
  *)
  module Unsafe : sig

    (** Insert raw text without any encoding *)
    val data : string wrap -> 'a elt

    (** Insert an XML node that is not implemented in this module.
        If it is a standard MathML node which is missing,
        please report to the Ocsigen team.
    *)
    val node : string -> ?a:'a attrib list -> 'b elt list_wrap -> 'c elt

    (** Insert an XML node without children
        that is not implemented in this module.
        If it is a standard MathML node which is missing,
        please report to the Ocsigen team.
    *)
    val leaf : string -> ?a:'a attrib list -> unit -> 'b elt

    (** Remove phantom type annotation on an element,
        to make it usable everywhere.
    *)
    val coerce_elt : 'a elt -> 'b elt

    (** Insert an attribute that is not implemented in this module.
        If it is a standard MathML attribute which is missing,
        please report to the Ocsigen team.
    *)
    val string_attrib : string -> string wrap -> 'a attrib

    (** Same, for float attribute *)
    val float_attrib : string -> float wrap -> 'a attrib

    (** Same, for int attribute *)
    val int_attrib : string -> int wrap -> 'a attrib

    (** Same, for a space-separated list of values *)
    val space_sep_attrib : string -> string list wrap -> 'a attrib

    (** Same, for a comma-separated list of values *)
    val comma_sep_attrib : string -> string list wrap -> 'a attrib

  end

end

(** Equivalent to {!T}, but without wrapping. *)
module type NoWrap = T with module Xml.W = Xml_wrap.NoWrap


(** {2 Signature functors}
    See {{!page-"functors"}the manual of the functorial interface}. *)

(** Signature functor for {!Math_f.Make}. *)
module Make
    (Xml : Xml_sigs.T)
    (Html : H with module Xml := Xml) :
sig

  (** See {!module-type:Math_sigs.T}. *)
  module type T = T
    with type 'a Xml.W.t = 'a Xml.W.t
     and type 'a Xml.W.tlist = 'a Xml.W.tlist
     and type ('a,'b) Xml.W.ft = ('a,'b) Xml.W.ft
     and type Xml.uri = Xml.uri
     and type Xml.event_handler = Xml.event_handler
     and type Xml.mouse_event_handler = Xml.mouse_event_handler
     and type Xml.keyboard_event_handler = Xml.keyboard_event_handler
     and type Xml.touch_event_handler = Xml.touch_event_handler
     and type Xml.attrib = Xml.attrib
     and type Xml.elt = Xml.elt
     and module Html := Html

end

(** Wrapped functions, to be used with {!Math_f.Make_with_wrapped_functions}. *)
module type Wrapped_functions = sig

  module Xml : Xml_sigs.T

  val string_of_bool : (bool, string) Xml.W.ft

  val string_of_int : (int, string) Xml.W.ft

  val string_of_soup : ([< Math_types.soup], string) Xml.W.ft

  val string_of_length : (Css_types.Length.t, string) Xml.W.ft

  val string_of_color : ([< Css_types.Color.t], string) Xml.W.ft

  val string_of_scriptlevel : ([< Math_types.scriptlevel], string) Xml.W.ft

  val string_of_selection : (int, string) Xml.W.ft

end
