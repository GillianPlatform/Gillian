let test_suites : unit Alcotest.test list =
  [
    ("Gil_syntax.Reducers", Gil_syntax_tests.Visitors.tests);
    ("Gil_syntax.Literals", Gil_syntax_tests.Literals.tests);
  ]

let () = Alcotest.run "Gillian" test_suites
