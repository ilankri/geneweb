let normalize () =
  let cases =
    [
      ("[foo-bar] - boobar (baz)", "foo-bar, boobar (baz)");
      ("[foo-bar - boobar (baz)", "[foo-bar - boobar (baz)");
      ("[foo-bar] boobar (baz)", "[foo-bar] boobar (baz)");
    ]
  in
  List.iter
    (fun (input, expected) ->
      Geneweb_test_utils.Check.string expected (Geneweb.Place.normalize input))
    cases

let split_suburb () =
  let cases =
    [
      ("[foo-bar] - boobar (baz)", ("foo-bar", "boobar (baz)"));
      ("boobar (baz)", ("", "boobar (baz)"));
    ]
  in
  List.iter
    (fun (input, expected) ->
      Geneweb_test_utils.Check.string_pair expected
        (Geneweb.Place.split_suburb input))
    cases

let only_suburb () =
  let cases =
    [ ("[foo-bar] - boobar (baz)", "foo-bar"); ("boobar (baz)", "") ]
  in
  List.iter
    (fun (input, expected) ->
      Geneweb_test_utils.Check.string expected (Geneweb.Place.only_suburb input))
    cases

let without_suburb () =
  let cases =
    [
      ("[foo-bar] - boobar (baz)", "boobar (baz)");
      ("boobar (baz)", "boobar (baz)");
    ]
  in
  List.iter
    (fun (input, expected) ->
      Geneweb_test_utils.Check.string expected
        (Geneweb.Place.without_suburb input))
    cases

let compare_places () =
  let cases =
    [
      ("boobar (baz)", "boobar (baz)", 0);
      ("baz (boobar)", "boobar (baz)", -1);
      ("baz (boobar)", "[foo-bar] - baz (boobar)", -1);
      ("[bar-foo] - baz (boobar)", "[foo-bar] - baz (boobar)", -1);
      ("[foo-bar] - baz (boobar)", "[bar-foo] - boobar (baz)", -1);
      ("[foo-bar] - ebaz (boobar)", "[bar-foo] - éboobar (baz)", -1);
      ( "[foo-bar] - baz, boobar, barboo",
        "[foo-bar] - baz, boobar, barboo, bam",
        -1 );
    ]
  in
  List.iter
    (fun (p1, p2, expected) ->
      Geneweb_test_utils.Check.int expected (Geneweb.Place.compare_places p1 p2))
    cases

let test_advanced_search_place_limit () =
  let make_env l = List.map (fun (k, v) -> (k, Adef.encoded v)) l in
  let env1 =
    make_env
      [ ("search_type", "OR"); ("place", "Paris"); ("event_birth", "on") ]
  in
  let q1 = Geneweb.Page.Advanced_search.Query_params.from_env env1 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q1);
  let q1 = Option.get q1 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit defaults to 500 for place search" Alcotest.int
    (Some Geneweb.Page.Advanced_search.default_place_search_limit) q1.limit;

  let env2 =
    make_env
      [
        ("search_type", "OR");
        ("place", "Paris");
        ("event_birth", "on");
        ("max", "100");
      ]
  in
  let q2 = Geneweb.Page.Advanced_search.Query_params.from_env env2 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q2);
  let q2 = Option.get q2 in
  Geneweb_test_utils.Check.option ~pos:__POS__ ~msg:"Explicit max is respected"
    Alcotest.int (Some 100) q2.limit;

  let env3 =
    make_env
      [
        ("search_type", "OR");
        ("place", "Paris");
        ("event_birth", "on");
        ("surname", "Dupont");
      ]
  in
  let q3 = Geneweb.Page.Advanced_search.Query_params.from_env env3 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q3);
  let q3 = Option.get q3 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit is None when surname is provided" Alcotest.int None q3.limit;

  let env4 =
    make_env
      [
        ("search_type", "OR");
        ("place", "Paris");
        ("event_birth", "on");
        ("first_name", "Jean");
      ]
  in
  let q4 = Geneweb.Page.Advanced_search.Query_params.from_env env4 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q4);
  let q4 = Option.get q4 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit is None when first_name is provided" Alcotest.int None q4.limit;

  let env5 = make_env [ ("surname", "Dupont") ] in
  let q5 = Geneweb.Page.Advanced_search.Query_params.from_env env5 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q5);
  let q5 = Option.get q5 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit is None for surname-only search" Alcotest.int None q5.limit;

  let env6 =
    make_env
      [
        ("search_type", "OR");
        ("place", "Paris");
        ("event_birth", "on");
        ("alias_pubname_qualifiers", "The Great");
      ]
  in
  let q6 = Geneweb.Page.Advanced_search.Query_params.from_env env6 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q6);
  let q6 = Option.get q6 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit is None when alias is provided" Alcotest.int None q6.limit;

  let env7 =
    make_env
      [ ("search_type", "OR"); ("event_birth", "on"); ("date1_yyyy", "1900") ]
  in
  let q7 = Geneweb.Page.Advanced_search.Query_params.from_env env7 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q7);
  let q7 = Option.get q7 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit is None when event has only date and no place" Alcotest.int None
    q7.limit;

  let env8 = make_env [ ("search_type", "AND"); ("birth_place", "Paris") ] in
  let q8 = Geneweb.Page.Advanced_search.Query_params.from_env env8 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q8);
  let q8 = Option.get q8 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit defaults to 500 for AND search by place" Alcotest.int
    (Some Geneweb.Page.Advanced_search.default_place_search_limit) q8.limit;

  let env9 =
    make_env [ ("search_type", "AND"); ("birth_place", "Paris"); ("max", "50") ]
  in
  let q9 = Geneweb.Page.Advanced_search.Query_params.from_env env9 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q9);
  let q9 = Option.get q9 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Explicit max is respected in AND search by place" Alcotest.int
    (Some 50) q9.limit;

  let env10 =
    make_env [ ("search_type", "AND"); ("birth_date1_yyyy", "1900") ]
  in
  let q10 = Geneweb.Page.Advanced_search.Query_params.from_env env10 in
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Query_params parsed" true
    (Option.is_some q10);
  let q10 = Option.get q10 in
  Geneweb_test_utils.Check.option ~pos:__POS__
    ~msg:"Limit is None for AND search without place" Alcotest.int None
    q10.limit

let v =
  [
    Geneweb_test_utils.Check.suite "place-normalize"
      [ Geneweb_test_utils.Check.case "Place normalize" normalize ];
    Geneweb_test_utils.Check.suite "place-split-suburb"
      [ Geneweb_test_utils.Check.case "Place split suburb" split_suburb ];
    Geneweb_test_utils.Check.suite "place-only-suburb"
      [ Geneweb_test_utils.Check.case "Place only suburb" only_suburb ];
    Geneweb_test_utils.Check.suite "place-without-suburb"
      [ Geneweb_test_utils.Check.case "Place without suburb" without_suburb ];
    Geneweb_test_utils.Check.suite "place-compare"
      [ Geneweb_test_utils.Check.case "Place compare" compare_places ];
    Geneweb_test_utils.Check.suite "place-advanced-search-limit"
      [
        Geneweb_test_utils.Check.case "Advanced search place limit"
          test_advanced_search_place_limit;
      ];
  ]
