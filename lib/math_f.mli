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

(** Typesafe constructors for MathML documents (Functorial interface)

    This module is experimental, it may lack of some attributes,
    and the interface is very low level and do not take deeply into account
    the needs of MathML elements.

    See {{!page-"functors"}the manual of the functorial interface}.
*)

(** Create a new implementation of [Math], using the given underlying [Xml]
    implementation. Will output a module of type {!Math_sigs.T} with
    the various type equalities.

    If your [Xml] implementation uses a special function wrapping, use
    {!Make_with_wrapped_functions}.
*)
module Make
    (Xml : Xml_sigs.T with type ('a, 'b) W.ft = ('a -> 'b))
    (Html : Math_sigs.H with module Xml = Xml)
  : Math_sigs.Make(Xml)(Html).T
    with type +'a elt = Xml.elt
     and type +'a attrib = Xml.attrib

(** The standard set of wrapped functions, when [W.ft] is the regular function. *)
module Wrapped_functions
    (Xml: Xml_sigs.T with type ('a, 'b) W.ft = 'a -> 'b)
  : Math_sigs.Wrapped_functions with module Xml = Xml

(** Similar to {!Make} but with a custom set of wrapped functions. *)
module Make_with_wrapped_functions
    (Xml : Xml_sigs.T)
    (_ : Math_sigs.Wrapped_functions with module Xml = Xml)
    (Html : Math_sigs.H with module Xml = Xml)
  : Math_sigs.Make(Xml)(Html).T
    with type +'a elt = Xml.elt
     and type +'a attrib = Xml.attrib
