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

(** MathML types with variants, goes with {!Math_sigs.T}. *)

(** This module defines basic data types for data, attributes
    and element occurring in MathML documents.
    It is based on the specification available at https://www.w3.org/TR/mathml-core.

    This module is experimental, it may lack of some attributes,
    and the interface is very low level and do not take deeply into account
    the needs of MathML elements. *)

(* Some attribute and elements are tagged with XXX: they
   may be improved and do not match completely the MathML spec *)

(** {1 Categories of elements and attributes} *)

(** This part defines the categories of elements and attributes *)

(** {2 Elements} *)

(** {2 Attributes } *)

type event_attr = Html_types.events

type global_attr =
  [ | `Autofocus | `Class | `User_data | `Dir | `Id | `Style | `TabIndex
    | `DisplayStyle | `MathBackground | `MathColor | `MathSize | `ScriptLevel
    | `Nonce
    | event_attr ]

type annotation_attr = [global_attr | `Encoding]

type mi_attr = [global_attr | `MathVariant]

type mo_attr =
  [
    | global_attr
    | `Form
    | `Fence
    | `Separator
    | `Lspace
    | `Rspace
    | `Stretchy
    | `Symmetric
    | `MaxSize
    | `MinSize
    | `LargeOp
    | `MovableLimits
  ]

type mspace_attr = [global_attr | `Width | `Height | `Depth]

type mpadded_attr =
  [
    | global_attr
    | `Height
    | `Depth
    | `Width
    | `Lspace
    | `Voffset
  ]

type munder_attr = [global_attr | `AccentUnder | `Align]

type mover_attr = [global_attr | `Accent | `Align]

type mtd_attr = [global_attr | `ColumnSpan | `RowSpan]

type maction_attr = [global_attr | `ActionType | `Selection]

type math_variant = [`Normal]

type semantics_attr = [global_attr | `Encoding]

type math_attr = [global_attr | `Display | `AltText]

type actiontype = [`Toggle | `StatusLine | `Tooltip | `T of string]
  (** This is not part of MathML Core,
      but can be implemented using JavaScript and CSS polyfills. *)

type scriptlevel = [`Rel of int | `Abs of int]

type soup =
  [ `Ltr
  | `Rtl
  | `Normal
  | `Infix
  | `Prefix
  | `Postfix
  | `Left
  | `Right
  | `Center
  | `Block
  | `Inline
  | `Toggle
  | `StatusLine
  | `Tooltip
  | `T of string
  ]

(** {2 Generic data types} *)

type spacestrings = string list
type commastrings = string list
type semicolonstrings = string list

(** {2 Colors} *)

type length = Css_types.Length.t
type bg = Css_types.Color.bg
type fg = Css_types.Color.fg


type pcdata = [ `PCDATA ]
type txt = [ | `PCDATA ]

(** {1 Element} *)

(*-ELEMENTS-*)
type math = [ | `Math ]
type annotation = [ | `Annotation ] (* TODO distinct tags? *)

type token_expression = [`Mi | `Mn | `Mo | `Mtext | `Mspace | `Ms]

type presentation_expression =
  [
    | token_expression
    | `Mrow
    | `Mfrac
    | `Msqrt
    | `Mroot
    | `Mstyle
    | `Merror
    | `Mpadded
    | `Mphantom
    | `Msub
    | `Msup
    | `Msubsup
    | `Munder
    | `Mover
    | `Munderover
    | `Mmultiscripts
    | `Mtable
    | `Maction
  ]

type math_content = [`Semantics | presentation_expression]
