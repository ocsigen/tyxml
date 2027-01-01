open Tyxml

let tyxml_tests l =
  let f (name, ty, s) =
    let to_string = Format.asprintf "%a" (Math.pp_elt ()) in
    name, `Quick, fun () -> Alcotest.(check string) name (to_string ty) s
  in
  List.map f l

let math_attributes = "mathml attributes", tyxml_tests Math.[

  "mi data-foo",
  mi ~a:[ a_user_data "foo" "valfoo" ] (txt "42"),
  "<mi data-foo=\"valfoo\">42</mi>" ;

  (* TODO colors: hex, fn, oklch (different angles) *)

]

let math_events = "mathml events", tyxml_tests Math.[

  "global event handlers",
  mi ~a:[ a_onfocus "f()" ; a_onblur "g()" ; a_onkeydown "h(event)" ;
          a_onwheel "i(event)" ; a_onpointerdown "j(event)" ] (txt "2"),
  {|<mi onfocus="f()" onblur="g()" onkeydown="h(event)" onwheel="i(event)" onpointerdown="j(event)">2</mi>|} ;

]

let math_document = "mathml document", tyxml_tests Math.[

  "embedded HTML",
  mtext Html.[b [txt "bold"]],
  {|<mtext><b>bold</b></mtext>|} ;

  "normal distribution",
  mtext [math [
    mfrac
      (mn (txt "1"))
      (mrow [
        mi (txt "σ");
        msqrt [mn (txt "2"); mi (txt "π")]]);
    msup
      (mi (txt "e"))
      (mrow [
        mo (txt "−");
        mfrac (mn (txt "1")) (mn (txt "2"));
        (msup
          (mrow [
            mo (txt "(");
            mfrac
              (mrow [mi (txt "x"); mo (txt "−"); mi (txt "μ")])
              (mi (txt "σ"));
            mo (txt ")")])
          (mn (txt "2")));
      ]);
  ]],
  {|<mtext><math xmlns="http://www.w3.org/1998/Math/MathML"><mfrac><mn>1</mn><mrow><mi>σ</mi><msqrt><mn>2</mn><mi>π</mi></msqrt></mrow></mfrac><msup><mi>e</mi><mrow><mo>−</mo><mfrac><mn>1</mn><mn>2</mn></mfrac><msup><mrow><mo>(</mo><mfrac><mrow><mi>x</mi><mo>−</mo><mi>μ</mi></mrow><mi>σ</mi></mfrac><mo>)</mo></mrow><mn>2</mn></msup></mrow></msup></math></mtext>|} ;

]

(* MathML 3 defines no DTD and recommends against a doctype declaration, so
   nothing precedes the root element. *)
let math_printing = "mathml printing", [
  "no doctype", `Quick, (fun () ->
    Alcotest.(check string) "no doctype"
      {|<math xmlns="http://www.w3.org/1998/Math/MathML"></math>|}
      (Format.asprintf "%a" (Html.pp_elt ())
         Math.(math []))) ;
]

let tests = [
  math_attributes ;
  math_events ;
  math_document ;
  math_printing
]

let () = Alcotest.run "tyxml-math" tests
