open Gil_syntax

let test_list_equal () =
  let open Literal in
  let one = Int Z.one and two = Int (Z.of_int 2) in
  let check msg expected a b =
    Alcotest.(check bool) msg expected (equal a b);
    Alcotest.(check bool) (msg ^ " (flipped)") expected (equal b a)
  in
  check "Identical lists are equal" true
    (LList [ one; two ])
    (LList [ one; two ]);
  check "Lists with different elements are not equal" false
    (LList [ one; two ])
    (LList [ one; one ]);
  check "Lists of different lengths are not equal" false (LList [ one ])
    (LList [ one; two ]);
  check "Empty and non-empty lists are not equal" false (LList [])
    (LList [ one ]);
  check "Nested lists of different lengths are not equal" false
    (LList [ LList [ one ] ])
    (LList [ LList [ one; two ] ])

let tests = [ ("literal_list_equal", `Quick, test_list_equal) ]
