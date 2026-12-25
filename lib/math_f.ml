(* TyXML
 * http://www.ocsigen.org/tyxml
 * Copyright (C) 2010 by Simon Castellan
 * Copyright (C) 2010 by Cecile Herbelin
 * Copyright (C) 2010 by Vincent Balat
 * Copyright (C) 2026 by Guillaume Huysmans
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

(** Type instantiations for MathML *)

(** This module defines basic data types for data, attributes
    and element occurring in MathML documents.
    It is based on the specification available at https://www.w3.org/TR/mathml-core.

    This module is experimental, it may lack of some attributes,
    and the interface is very low level and do not take deeply into account
    the needs of MathML elements. *)

module Make_with_wrapped_functions

    (Xml : Xml_sigs.T)
    (C : Math_sigs.Wrapped_functions with module Xml = Xml)
    (Html : Math_sigs.H with module Xml := Xml) =

struct

  module Xml = Xml
  module W = Xml.W

  module Info = struct
    let content_type = "application/mathml+xml"
    let alternative_content_types = []
    let emptytags = []
    let version = "MathML 3"
    let standard = "https://www.w3.org/TR/mathml-core"
    let namespace = "http://www.w3.org/1998/Math/MathML"
    (* MathML 3 recommends against a doctype declaration.
       The printers skips an empty doctype. *)
    let doctype = ""
  end


  (* Mandatory XML stuff. *)

  type 'a attrib = Xml.attrib

  type +'a elt = Xml.elt

  type 'a wrap = 'a W.t
  type 'a list_wrap = 'a W.tlist

  type ('a, 'b) nullary = ?a: (('a attrib) list) -> unit -> 'b elt

  type ('a, 'b, 'c) unary = ?a: (('a attrib) list) -> 'b elt wrap -> 'c elt

  type ('a, 'b, 'c, 'd) binary =
    ?a: (('a attrib) list) -> 'b elt wrap -> 'c elt wrap -> 'd elt

  type ('a, 'b, 'c, 'd, 'e) ternary =
    ?a: (('a attrib) list) ->
    'b elt wrap -> 'c elt wrap -> 'd elt wrap -> 'e elt

  type ('a, 'b, 'c) star =
    ?a: (('a attrib) list) -> ('b elt) list_wrap -> 'c elt

  module Html = Html

  let tot x = x

  let totl x = x

  let toelt x = x

  let toeltl x = x

  let to_attrib x = x

  let nullary tag ?a () =
    Xml.node ?a tag (W.nil ())

  let unary tag ?a elt =
    Xml.node ?a tag (W.singleton elt)

  let binary tag ?a elt elt' =
    Xml.node ?a tag W.(cons elt (singleton elt'))

  let ternary tag ?a elt elt' elt'' =
    Xml.node ?a tag W.(cons elt (cons elt' (singleton elt'')))

  let star tag ?a elts = Xml.node ?a tag elts

  let to_xmlattribs x = x

  let string_attrib = Xml.string_attrib

  (* Custom XML attributes *)

  let user_attrib f name v =
    Xml.string_attrib name (W.fmap f v)

  let bool_attrib = user_attrib C.string_of_bool

  let int_attrib = user_attrib C.string_of_int

  let soup_attrib name x = user_attrib C.string_of_soup name x

  let length_attrib name x = user_attrib C.string_of_length name x

  let color_attrib name x = user_attrib C.string_of_color name x

  (* MathML attributes *)

  let txt s = Xml.pcdata s

  (* HTML global attributes *)
  let a_id = string_attrib "id"
  let a_user_data name = string_attrib ("data-" ^ name)
  let a_autofocus () = string_attrib "autofocus" (W.return "autofocus")
  let a_tabindex = int_attrib "tabindex"
  let a_class = Xml.space_sep_attrib "class"
  let a_style = string_attrib "style"

  let a_dir x = soup_attrib "dir" x
  let a_displaystyle = bool_attrib "displaystyle"
  let a_mathsize x = length_attrib "mathsize" x
  let a_nonce = string_attrib "nonce"
  let a_mathbackground x = color_attrib "mathbackground" x
  let a_mathcolor x = color_attrib "mathcolor" x
  let a_encoding = string_attrib "encoding"
  let a_mathvariant x = soup_attrib "mathvariant" x
  let a_form x = soup_attrib "form" x
  let a_fence = bool_attrib "fence"
  let a_separator = bool_attrib "separator"
  let a_lspace x = length_attrib "lspace" x
  let a_rspace x = length_attrib "rspace" x
  let a_maxsize x = length_attrib "maxsize" x
  let a_minsize x = length_attrib "minsize" x
  let a_stretchy = bool_attrib "stretchy"
  let a_symmetric = bool_attrib "symmetric"
  let a_largeop = bool_attrib "largeop"
  let a_movablelimits = bool_attrib "movablelimits"
  let a_height x = length_attrib "height" x
  let a_depth x = length_attrib "depth" x
  let a_width x = length_attrib "width" x
  let a_linethickness x = length_attrib "linethickness" x
  let a_voffset x = length_attrib "voffset" x
  let a_accentunder = bool_attrib "accentunder"
  let a_align x = soup_attrib "align" x
  let a_accent = bool_attrib "accent"
  let a_columnspan = int_attrib "columnspan"
  let a_rowspan = int_attrib "rowspan"
  let a_actiontype x = soup_attrib "actiontype" x
  let a_display x = soup_attrib "display" x
  let a_alttext = string_attrib "alttext"

  let a_scriptlevel x = user_attrib C.string_of_scriptlevel "scriptlevel" x

  let a_selection = user_attrib C.string_of_selection "selection"

  (** Javascript events *)

  let a_onabort = Xml.event_handler_attrib "onabort"
  let a_onerror = Xml.event_handler_attrib "onerror"
  let a_onscroll = Xml.event_handler_attrib "onscroll"

  (** Javascript mouse events *)

  let a_onauxclick = Xml.mouse_event_handler_attrib "onauxclick"
  let a_onblur = Xml.event_handler_attrib "onblur"
  let a_oncancel = Xml.event_handler_attrib "oncancel"
  let a_oncanplay = Xml.event_handler_attrib "oncanplay"
  let a_oncanplaythrough = Xml.event_handler_attrib "oncanplaythrough"
  let a_onchange = Xml.event_handler_attrib "onchange"
  let a_onclose = Xml.event_handler_attrib "onclose"
  let a_oncontextmenu = Xml.mouse_event_handler_attrib "oncontextmenu"
  let a_oncuechange = Xml.event_handler_attrib "oncuechange"
  let a_ondblclick = Xml.mouse_event_handler_attrib "ondblclick"
  let a_ondrag = Xml.mouse_event_handler_attrib "ondrag"
  let a_ondragend = Xml.mouse_event_handler_attrib "ondragend"
  let a_ondragenter = Xml.mouse_event_handler_attrib "ondragenter"
  let a_ondragleave = Xml.mouse_event_handler_attrib "ondragleave"
  let a_ondragover = Xml.mouse_event_handler_attrib "ondragover"
  let a_ondragstart = Xml.mouse_event_handler_attrib "ondragstart"
  let a_ondrop = Xml.mouse_event_handler_attrib "ondrop"
  let a_ondurationchange = Xml.event_handler_attrib "ondurationchange"
  let a_onemptied = Xml.event_handler_attrib "onemptied"
  let a_onended = Xml.event_handler_attrib "onended"
  let a_onfocus = Xml.event_handler_attrib "onfocus"
  let a_ongotpointercapture =
    Xml.mouse_event_handler_attrib "ongotpointercapture"
  let a_oninput = Xml.event_handler_attrib "oninput"
  let a_oninvalid = Xml.event_handler_attrib "oninvalid"
  let a_onkeydown = Xml.keyboard_event_handler_attrib "onkeydown"
  let a_onkeypress = Xml.keyboard_event_handler_attrib "onkeypress"
  let a_onkeyup = Xml.keyboard_event_handler_attrib "onkeyup"
  let a_onloadeddata = Xml.event_handler_attrib "onloadeddata"
  let a_onloadedmetadata = Xml.event_handler_attrib "onloadedmetadata"
  let a_onloadstart = Xml.event_handler_attrib "onloadstart"
  let a_onlostpointercapture =
    Xml.mouse_event_handler_attrib "onlostpointercapture"
  let a_onpause = Xml.event_handler_attrib "onpause"
  let a_onplay = Xml.event_handler_attrib "onplay"
  let a_onplaying = Xml.event_handler_attrib "onplaying"
  let a_onpointercancel = Xml.mouse_event_handler_attrib "onpointercancel"
  let a_onpointerdown = Xml.mouse_event_handler_attrib "onpointerdown"
  let a_onpointerenter = Xml.mouse_event_handler_attrib "onpointerenter"
  let a_onpointerleave = Xml.mouse_event_handler_attrib "onpointerleave"
  let a_onpointermove = Xml.mouse_event_handler_attrib "onpointermove"
  let a_onpointerout = Xml.mouse_event_handler_attrib "onpointerout"
  let a_onpointerover = Xml.mouse_event_handler_attrib "onpointerover"
  let a_onpointerup = Xml.mouse_event_handler_attrib "onpointerup"
  let a_onprogress = Xml.event_handler_attrib "onprogress"
  let a_onratechange = Xml.event_handler_attrib "onratechange"
  let a_onseeked = Xml.event_handler_attrib "onseeked"
  let a_onseeking = Xml.event_handler_attrib "onseeking"
  let a_onselect = Xml.event_handler_attrib "onselect"
  let a_onshow = Xml.event_handler_attrib "onshow"
  let a_onstalled = Xml.event_handler_attrib "onstalled"
  let a_onsubmit = Xml.event_handler_attrib "onsubmit"
  let a_onsuspend = Xml.event_handler_attrib "onsuspend"
  let a_ontimeupdate = Xml.event_handler_attrib "ontimeupdate"
  let a_onvolumechange = Xml.event_handler_attrib "onvolumechange"
  let a_onwaiting = Xml.event_handler_attrib "onwaiting"
  let a_onwheel = Xml.mouse_event_handler_attrib "onwheel"

  let a_onclick = Xml.mouse_event_handler_attrib "onclick"
  let a_onmousedown = Xml.mouse_event_handler_attrib "onmousedown"
  let a_onmouseup = Xml.mouse_event_handler_attrib "onmouseup"
  let a_onmouseover = Xml.mouse_event_handler_attrib "onmouseover"
  let a_onmouseout = Xml.mouse_event_handler_attrib "onmouseout"
  let a_onmousemove = Xml.mouse_event_handler_attrib "onmousemove"

  (** Javascript touch events *)
  let a_ontouchstart = Xml.touch_event_handler_attrib "ontouchstart"
  let a_ontouchend = Xml.touch_event_handler_attrib "ontouchend"
  let a_ontouchmove = Xml.touch_event_handler_attrib "ontouchmove"
  let a_ontouchcancel = Xml.touch_event_handler_attrib "ontouchcancel"

  let annotation = unary "annotation"
  let annotation_xml = star "annotation-xml"
  let mi = unary "mi"
  let mn = unary "mn"
  let mo = unary "mo"
  let mtext ?a l = star ?a "mtext" (Html.toeltl l)
  let mspace = nullary "mspace"
  let ms = unary "ms"
  let mrow = star "mrow"
  let mfrac = binary "mfrac"
  let msqrt = star "msqrt"
  let mroot = binary "mroot"
  let mstyle = star "mstyle"
  let merror = star "merror"
  let mpadded = star "mpadded"
  let mphantom = star "mphantom"
  let msub = binary "msub"
  let msup = binary "msup"
  let msubsup = ternary "msubsup"
  let munder = binary "munder"
  let mover = binary "mover"
  let munderover = ternary "munderover"
  let mprescripts = nullary "mprescripts"
  let mtable = star "mtable"
  let mtr = star "mtr"
  let mtd = star "mtd"
  let maction = star "maction"

  let semantics ?a h t = star ?a "semantics" (W.cons h t)

  let mmultiscripts ?a x post pre_o =
    star ?a "mmultiscripts" @@
    match pre_o with
    | None -> W.cons x post
    | Some (mprescripts, pre) -> W.(append (cons x post) (cons mprescripts pre))

  let math ?(a = []) children =
    let attribs =
      string_attrib "xmlns" (W.return Info.namespace)
      :: to_xmlattribs a
    in
    star ~a:(attribs) "math" children

  type doc = [ `Math ] elt
  let doc_toelt x = x
  let tohtml x = doc_toelt x |> Html.tot

  module I = Xml_stream.Import(Xml)
  let of_seq s = totl @@ I.of_seq s

  module Unsafe = struct

    let data s = Xml.encodedpcdata s

    let leaf tag ?a () = Xml.leaf ?a tag

    let node tag ?a elts = Xml.node ?a tag elts

    let coerce_elt x = x

    let float_attrib = Xml.float_attrib

    let int_attrib = Xml.int_attrib

    let string_attrib = Xml.string_attrib

    let space_sep_attrib = Xml.space_sep_attrib

    let comma_sep_attrib = Xml.comma_sep_attrib

  end

end

module Wrapped_functions
    (Xml : Xml_sigs.T with type ('a,'b) W.ft = 'a -> 'b) =
struct

  module Xml = Xml

  let string_of_bool = string_of_bool

  let string_of_int = string_of_int

  let string_of_soup = function
    | `Ltr -> "ltr"
    | `Rtl -> "rtl"
    | `Normal -> "normal"
    | `Infix -> "infix"
    | `Prefix -> "prefix"
    | `Postfix -> "postfix"
    | `Left -> "left"
    | `Right -> "right"
    | `Center -> "center"
    | `Block -> "block"
    | `Inline -> "inline"
    | `Toggle -> "toggle"
    | `StatusLine -> "statusline"
    | `Tooltip -> "tooltip"
    | `T s -> s

  let string_of_font_relative = function
    | `Em -> "em"
    | `Ex -> "ex"
    | `Cap -> "cap"
    | `Ch -> "ch"
    | `Ic -> "ic"
    | `Lh -> "lh"

  let string_of_viewport_percentage = function
    | `Vw -> "vw"
    | `Vh -> "vh"
    | `Vi -> "vi"
    | `Vb -> "vb"
    | `Vmin -> "vmin"
    | `Vmax -> "vmax"

  let string_of_absolute = function
    | `Cm -> "cm"
    | `Mm -> "mm"
    | `Q -> "q"
    | `In -> "in"
    | `Pt -> "pt"
    | `Pc -> "pc"
    | `Px -> "px"

  open Css_types

  let string_of_u = function
    | #Length.font_relative as fr -> string_of_font_relative fr
    | `R fr -> "r" ^ string_of_font_relative fr
    | #Length.viewport_percentage as vp -> string_of_viewport_percentage vp
    | `L vp -> "l" ^ string_of_viewport_percentage vp
    | `S vp -> "s" ^ string_of_viewport_percentage vp
    | `D vp -> "d" ^ string_of_viewport_percentage vp
    | #Length.absolute as a -> string_of_absolute a
    | `Percent -> "%"

  let string_of_length (n, uo) =
    Printf.sprintf "%g%s" n
    begin match uo with
    | None -> ""
    | Some u -> string_of_u u
    end

  let string_of_numper = function
    | `N x -> Printf.sprintf "%g" x
    | `Percent x -> Printf.sprintf "%g%%" x

  let string_of_angle a =
    let x, u =
      match a with
      | `D x -> x, "deg"
      | `R x -> x, "rad"
      | `G x -> x, "grad"
      | `Turn x -> x, "turn"
    in
    Printf.sprintf "%g%s" x u

  let pp_numpern () = function
    | #numper as x -> string_of_numper x
    | `None -> "none"

  let pp_anglen () = function
    | #angle as a -> string_of_angle a
    | `None -> "none"

  let string_of_hex h =
    let m x = x land 0xff in
    let n x = x land 0xf in
    match h with
    | `Hex6 i ->
      if i land (lnot 0xffffff) = 0 then
        Printf.sprintf "#%02x%02x%02x" (i lsr 16) (m (i lsr 8)) (m i)
      else
        invalid_arg "Hex6"
    | `Hex8 i ->
      if i land (lnot 0xffffffff) = 0 then
        Printf.sprintf "#%02x%02x%02x%02x" (i lsr 24) (m (i lsr 16)) (m (i lsr 8)) (m i)
      else
        invalid_arg "Hex8"
    | `Hex3 i ->
      if i land (lnot 0xfff) = 0 then
        Printf.sprintf "#%1x%1x%1x" (i lsr 8) (n (i lsr 4)) (n i)
      else
        invalid_arg "Hex3"
    | `Hex4 i ->
      if i land (lnot 0xffff) = 0 then
        Printf.sprintf "#%1x%1x%1x%1x" (i lsr 12) (n (i lsr 8)) (n (i lsr 4)) (n i)
      else
        invalid_arg "Hex4"

  let pp_huen () = function
    | #Color.anglen as a -> pp_anglen () a
    | `N x -> Printf.sprintf "%g" x

  let string_of_cie c =
    let p = pp_numpern in
    let q = pp_huen in
    let po () = function
      | None -> ""
      | Some n -> "/" ^ pp_numpern () n
    in
    match c with
    | `Lab (l, a, b, al) -> Printf.sprintf "lab(%a %a %a%a)" p l p a p b po al
    | `LCH (l, c, h, al) -> Printf.sprintf "lch(%a %a %a%a)" p l p c q h po al

  let string_of_fn f =
    let p = pp_numpern in
    let q = pp_huen in
    match f with
    | `RGB (r, g, b) -> Printf.sprintf "rgb(%a %a %a)" p r p g p b
    | `RGBA (r, g, b, a) -> Printf.sprintf "rgb(%a %a %a/%a)" p r p g p b p a
    | `HSL (h, s, l) -> Printf.sprintf "hsl(%a %a %a)" q h p s p l
    | `HSLA (h, s, l, a) -> Printf.sprintf "hsl(%a %a %a/%a)" q h p s p l p a
    | `HWB (h, w, b, None) -> Printf.sprintf "hwb(%a %a %a)" q h p w p b
    | `HWB (h, w, b, Some a) -> Printf.sprintf "hwb(%a %a %a/%a)" q h p w p b p a
    | #Color.cie as c -> string_of_cie c
    | `Ok c -> "ok" ^ string_of_cie c
    | `Color c -> "color(" ^ c ^ ")"

  let string_of_named = function
    | `AliceBlue -> "AliceBlue"
    | `AntiqueWhite -> "AntiqueWhite"
    | `Aqua -> "Aqua"
    | `Aquamarine -> "Aquamarine"
    | `Azure -> "Azure"
    | `Beige -> "Beige"
    | `Bisque -> "Bisque"
    | `Black -> "Black"
    | `BlanchedAlmond -> "BlanchedAlmond"
    | `Blue -> "Blue"
    | `BlueViolet -> "BlueViolet"
    | `Brown -> "Brown"
    | `BurlyWood -> "BurlyWood"
    | `CadetBlue -> "CadetBlue"
    | `Chartreuse -> "Chartreuse"
    | `Chocolate -> "Chocolate"
    | `Coral -> "Coral"
    | `CornflowerBlue -> "CornflowerBlue"
    | `Cornsilk -> "Cornsilk"
    | `Crimson -> "Crimson"
    | `Cyan -> "Cyan"
    | `DarkBlue -> "DarkBlue"
    | `DarkCyan -> "DarkCyan"
    | `DarkGoldenrod -> "DarkGoldenrod"
    | `DarkGray -> "DarkGray"
    | `DarkGreen -> "DarkGreen"
    | `DarkGrey -> "DarkGrey"
    | `DarkKhaki -> "DarkKhaki"
    | `DarkMagenta -> "DarkMagenta"
    | `DarkOliveGreen -> "DarkOliveGreen"
    | `DarkOrange -> "DarkOrange"
    | `DarkOrchid -> "DarkOrchid"
    | `DarkRed -> "DarkRed"
    | `DarkSalmon -> "DarkSalmon"
    | `DarkSeaGreen -> "DarkSeaGreen"
    | `DarkSlateBlue -> "DarkSlateBlue"
    | `DarkSlateGray -> "DarkSlateGray"
    | `DarkSlateGrey -> "DarkSlateGrey"
    | `DarkTurquoise -> "DarkTurquoise"
    | `DarkViolet -> "DarkViolet"
    | `DeepPink -> "DeepPink"
    | `DeepSkyBlue -> "DeepSkyBlue"
    | `DimGray -> "DimGray"
    | `DimGrey -> "DimGrey"
    | `DodgerBlue -> "DodgerBlue"
    | `Firebrick -> "Firebrick"
    | `FloralWhite -> "FloralWhite"
    | `ForestGreen -> "ForestGreen"
    | `Fuchsia -> "Fuchsia"
    | `Gainsboro -> "Gainsboro"
    | `GhostWhite -> "GhostWhite"
    | `Gold -> "Gold"
    | `Goldenrod -> "Goldenrod"
    | `Gray -> "Gray"
    | `Green -> "Green"
    | `GreenYellow -> "GreenYellow"
    | `Grey -> "Grey"
    | `Honeydew -> "Honeydew"
    | `HotPink -> "HotPink"
    | `IndianRed -> "IndianRed"
    | `Indigo -> "Indigo"
    | `Ivory -> "Ivory"
    | `Khaki -> "Khaki"
    | `Lavender -> "Lavender"
    | `LavenderBlush -> "LavenderBlush"
    | `LawnGreen -> "LawnGreen"
    | `LemonChiffon -> "LemonChiffon"
    | `LightBlue -> "LightBlue"
    | `LightCoral -> "LightCoral"
    | `LightCyan -> "LightCyan"
    | `LightGoldenrodYellow -> "LightGoldenrodYellow"
    | `LightGray -> "LightGray"
    | `LightGreen -> "LightGreen"
    | `LightGrey -> "LightGrey"
    | `LightPink -> "LightPink"
    | `LightSalmon -> "LightSalmon"
    | `LightSeaGreen -> "LightSeaGreen"
    | `LightSkyBlue -> "LightSkyBlue"
    | `LightSlateGray -> "LightSlateGray"
    | `LightSlateGrey -> "LightSlateGrey"
    | `LightSteelBlue -> "LightSteelBlue"
    | `LightYellow -> "LightYellow"
    | `Lime -> "Lime"
    | `LimeGreen -> "LimeGreen"
    | `Linen -> "Linen"
    | `Magenta -> "Magenta"
    | `Maroon -> "Maroon"
    | `MediumAquamarine -> "MediumAquamarine"
    | `MediumBlue -> "MediumBlue"
    | `MediumOrchid -> "MediumOrchid"
    | `MediumPurple -> "MediumPurple"
    | `MediumSeaGreen -> "MediumSeaGreen"
    | `MediumSlateBlue -> "MediumSlateBlue"
    | `MediumSpringGreen -> "MediumSpringGreen"
    | `MediumTurquoise -> "MediumTurquoise"
    | `MediumVioletRed -> "MediumVioletRed"
    | `MidnightBlue -> "MidnightBlue"
    | `MintCream -> "MintCream"
    | `MistyRose -> "MistyRose"
    | `Moccasin -> "Moccasin"
    | `NavajoWhite -> "NavajoWhite"
    | `Navy -> "Navy"
    | `OldLace -> "OldLace"
    | `Olive -> "Olive"
    | `OliveDrab -> "OliveDrab"
    | `Orange -> "Orange"
    | `OrangeRed -> "OrangeRed"
    | `Orchid -> "Orchid"
    | `PaleGoldenrod -> "PaleGoldenrod"
    | `PaleGreen -> "PaleGreen"
    | `PaleTurquoise -> "PaleTurquoise"
    | `PaleVioletRed -> "PaleVioletRed"
    | `PapayaWhip -> "PapayaWhip"
    | `PeachPuff -> "PeachPuff"
    | `Peru -> "Peru"
    | `Pink -> "Pink"
    | `Plum -> "Plum"
    | `PowderBlue -> "PowderBlue"
    | `Purple -> "Purple"
    | `RebeccaPurple -> "RebeccaPurple"
    | `Red -> "Red"
    | `RosyBrown -> "RosyBrown"
    | `RoyalBlue -> "RoyalBlue"
    | `SaddleBrown -> "SaddleBrown"
    | `Salmon -> "Salmon"
    | `SandyBrown -> "SandyBrown"
    | `SeaGreen -> "SeaGreen"
    | `Seashell -> "Seashell"
    | `Sienna -> "Sienna"
    | `Silver -> "Silver"
    | `SkyBlue -> "SkyBlue"
    | `SlateBlue -> "SlateBlue"
    | `SlateGray -> "SlateGray"
    | `SlateGrey -> "SlateGrey"
    | `Snow -> "Snow"
    | `SpringGreen -> "SpringGreen"
    | `SteelBlue -> "SteelBlue"
    | `Tan -> "Tan"
    | `Teal -> "Teal"
    | `Thistle -> "Thistle"
    | `Tomato -> "Tomato"
    | `Turquoise -> "Turquoise"
    | `Violet -> "Violet"
    | `Wheat -> "Wheat"
    | `White -> "White"
    | `WhiteSmoke -> "WhiteSmoke"
    | `Yellow -> "Yellow"
    | `YellowGreen -> "YellowGreen"

  let string_of_system = function
    | `AccentColor -> "AccentColor"
    | `AccentColorText -> "AccentColorText"
    | `ActiveText -> "ActiveText"
    | `ButtonBorder -> "ButtonBorder"
    | `ButtonFace -> "ButtonFace"
    | `ButtonText -> "ButtonText"
    | `Canvas -> "Canvas"
    | `CanvasText -> "CanvasText"
    | `Field -> "Field"
    | `FieldText -> "FieldText"
    | `GrayText -> "GrayText"
    | `Highlight -> "Highlight"
    | `HighlightText -> "HighlightText"
    | `LinkText -> "LinkText"
    | `Mark -> "Mark"
    | `MarkText -> "MarkText"
    | `SelectedItem -> "SelectedItem"
    | `SelectedItemText -> "SelectedItemText"
    | `VisitedText -> "VisitedText"

  let string_of_color = function
    | `Current -> "CurrentColor"
    | #Color.system as s -> string_of_system s
    (* base *)
    | #Color.hex as h -> string_of_hex h
    | #Color.fn as f -> string_of_fn f
    | #Color.named as n -> string_of_named n
    | `Transparent -> "Transparent"

  let string_of_scriptlevel = function
    | `Rel ofs when ofs > 0 -> Printf.sprintf "+%d" ofs
    | `Rel ofs -> Printf.sprintf "%d" ofs
    | `Abs n -> Printf.sprintf "%d" n

  let string_of_selection i =
    if i >= 1 then string_of_int i
    else invalid_arg "a_selection"
end

module Make
    (Xml : Xml_sigs.T with type ('a, 'b) W.ft = ('a -> 'b))
    (Html : Math_sigs.H with module Xml := Xml) =
  Make_with_wrapped_functions(Xml)(Wrapped_functions(Xml))(Html)
