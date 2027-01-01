module Length : sig
  type font_relative = [
    | `Em (** computed [font-size] *)
    | `Ex (** used x-height of the first available font *)
    | `Cap (** cap-height of the first available font *)
    | `Ch (** advance measure of the [0] glyph *)
    | `Ic (** typical advance measure of CJK letters *)
    | `Lh (** computed [line-height],
              converting [normal] to an absolute length
              by using only the metrics of the first available font *)
  ]

  type viewport_percentage = [
    | `Vw (** 1% of the width *)
    | `Vh (** 1% of the height *)
    | `Vi (** 1% of the size in the box's inline axis *)
    | `Vb (** 1% of the size of the initial containing block
              in the box's block axis *)
    | `Vmin (** minimum between [`Vw] and [`Vh] *)
    | `Vmax (** maximum between [`Vw] and [`Vh] *)
  ]

  type absolute = [
    | `Cm (** centimeters *)
    | `Mm (** millimeters *)
    | `Q (** quarter-millimeters *)
    | `In (** inches *)
    | `Pt (** points *)
    | `Pc (** picas *)
    | `Px (** pixels *)
  ]

  type u = [
    | font_relative
    | `R of font_relative (** relative to computed values on the root element *)
    | viewport_percentage
    | `L of viewport_percentage (** large viewport *)
    | `S of viewport_percentage (** small viewport *)
    | `D of viewport_percentage (** dynamic viewport *)
    | absolute
    | `Percent
  ]

  type t = float * u option
end

type numper = [`N of float | `Percent of float]

type angle = [`D of float | `R of float | `G of float | `Turn of float]

module Color : sig
  type none = [`None (** see 4.4 "missing" color components *)]
  type numpern = [numper | none]
  type anglen = [angle | none]

  type hex = [
    | `Hex6 of int (** RRGGBB *)
    | `Hex8 of int (** RRGGBBAA *)
    | `Hex3 of int (** RGB *)
    | `Hex4 of int (** RGBA *)
  ]

  type huen = [`N of float | anglen]

  type cie = [
    | `Lab of numpern * numpern * numpern * numpern option
    | `LCH of numpern * numpern * huen * numpern option
  ]

  type color = [`Color of string] (* TODO *)

  type fn = [
    | `RGB of numpern * numpern * numpern
    | `RGBA of numpern * numpern * numpern * numpern
    | `HSL of huen * numpern * numpern
    | `HSLA of huen * numpern * numpern * numpern
    | `HWB of huen * numpern * numpern * numpern option
    | cie | `Ok of cie
    | color
  ]

  type named = [
    | `AliceBlue
    | `AntiqueWhite
    | `Aqua
    | `Aquamarine
    | `Azure
    | `Beige
    | `Bisque
    | `Black
    | `BlanchedAlmond
    | `Blue
    | `BlueViolet
    | `Brown
    | `BurlyWood
    | `CadetBlue
    | `Chartreuse
    | `Chocolate
    | `Coral
    | `CornflowerBlue
    | `Cornsilk
    | `Crimson
    | `Cyan
    | `DarkBlue
    | `DarkCyan
    | `DarkGoldenrod
    | `DarkGray
    | `DarkGreen
    | `DarkGrey
    | `DarkKhaki
    | `DarkMagenta
    | `DarkOliveGreen
    | `DarkOrange
    | `DarkOrchid
    | `DarkRed
    | `DarkSalmon
    | `DarkSeaGreen
    | `DarkSlateBlue
    | `DarkSlateGray
    | `DarkSlateGrey
    | `DarkTurquoise
    | `DarkViolet
    | `DeepPink
    | `DeepSkyBlue
    | `DimGray
    | `DimGrey
    | `DodgerBlue
    | `Firebrick
    | `FloralWhite
    | `ForestGreen
    | `Fuchsia
    | `Gainsboro
    | `GhostWhite
    | `Gold
    | `Goldenrod
    | `Gray
    | `Green
    | `GreenYellow
    | `Grey
    | `Honeydew
    | `HotPink
    | `IndianRed
    | `Indigo
    | `Ivory
    | `Khaki
    | `Lavender
    | `LavenderBlush
    | `LawnGreen
    | `LemonChiffon
    | `LightBlue
    | `LightCoral
    | `LightCyan
    | `LightGoldenrodYellow
    | `LightGray
    | `LightGreen
    | `LightGrey
    | `LightPink
    | `LightSalmon
    | `LightSeaGreen
    | `LightSkyBlue
    | `LightSlateGray
    | `LightSlateGrey
    | `LightSteelBlue
    | `LightYellow
    | `Lime
    | `LimeGreen
    | `Linen
    | `Magenta
    | `Maroon
    | `MediumAquamarine
    | `MediumBlue
    | `MediumOrchid
    | `MediumPurple
    | `MediumSeaGreen
    | `MediumSlateBlue
    | `MediumSpringGreen
    | `MediumTurquoise
    | `MediumVioletRed
    | `MidnightBlue
    | `MintCream
    | `MistyRose
    | `Moccasin
    | `NavajoWhite
    | `Navy
    | `OldLace
    | `Olive
    | `OliveDrab
    | `Orange
    | `OrangeRed
    | `Orchid
    | `PaleGoldenrod
    | `PaleGreen
    | `PaleTurquoise
    | `PaleVioletRed
    | `PapayaWhip
    | `PeachPuff
    | `Peru
    | `Pink
    | `Plum
    | `PowderBlue
    | `Purple
    | `RebeccaPurple
    | `Red
    | `RosyBrown
    | `RoyalBlue
    | `SaddleBrown
    | `Salmon
    | `SandyBrown
    | `SeaGreen
    | `Seashell
    | `Sienna
    | `Silver
    | `SkyBlue
    | `SlateBlue
    | `SlateGray
    | `SlateGrey
    | `Snow
    | `SpringGreen
    | `SteelBlue
    | `Tan
    | `Teal
    | `Thistle
    | `Tomato
    | `Turquoise
    | `Violet
    | `Wheat
    | `White
    | `WhiteSmoke
    | `Yellow
    | `YellowGreen
  ]

  type fg_base = [hex | fn | named]

  type base = [fg_base | `Transparent]

  type system = [
    | `AccentColor (** Background of accented user interface controls. *)
    | `AccentColorText (** Text of accented user interface controls. *)
    | `ActiveText (** Text in active links. For light backgrounds, traditionally red. *)
    | `ButtonBorder (** The base border color for push buttons. *)
    | `ButtonFace (** The face background color for push buttons. *)
    | `ButtonText (** Text on push buttons. *)
    | `Canvas (** Background of application content or documents. *)
    | `CanvasText (** Text in application content or documents. *)
    | `Field (** Background of input fields. *)
    | `FieldText (** Text in input fields. *)
    | `GrayText (** Disabled text. (Often, but not necessarily, gray.) *)
    | `Highlight (** Background of selected text, for example from [::selection]. *)
    | `HighlightText (** Text of selected text. *)
    | `LinkText (** Text in non-active, non-visited links. For light backgrounds, traditionally blue. *)
    | `Mark (** Background of text that has been specially marked (such as by the HTML [mark] element). *)
    | `MarkText (** Text that has been specially marked (such as by the HTML [mark] element). *)
    | `SelectedItem (** Background of selected items, for example a selected checkbox. *)
    | `SelectedItemText (** Text of selected items. *)
    | `VisitedText (** Text in visited links. For light backgrounds, traditionally purple. *)
  ]

  type fg = [fg_base | `Current | system]

  type bg = [fg | `Transparent]
  type t = bg
end
