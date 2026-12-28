let tests : Outcome.t BatMap.String.t =
  BatMap.String.of_list
    [
      ( "conjunction",
        {
          Outcome.filepaths = [ "basic/conjunction.krt" ];
          root_module = "conjunction";
          limit = None;
          expected = [ [ ("First", "4"); ("Out", "6") ] ];
        } );
      ( "functor",
        {
          Outcome.filepaths = [ "basic/functor.krt" ];
          root_module = "functor";
          limit = None;
          expected = [ [ ("What", "'abc'['def']") ] ];
        } );
      ( "binaries",
        {
          Outcome.filepaths = [ "basic/binaries.krt" ];
          root_module = "binaries";
          limit = None;
          expected =
            [
              [ ("What", "\"My String\"") ];
              [ ("What", "\"Hello, World!\"") ];
              [ ("What", "\"☯️\"") ];
              [ ("What", "\"🍰\"") ];
            ];
        } );
      ( "numbers",
        {
          Outcome.filepaths = [ "basic/numbers.krt" ];
          root_module = "numbers";
          limit = None;
          expected = [ [ ("Out", "1.02500000000000000000e+03") ] ];
        } );
      ( "negative_decimals",
        {
          Outcome.filepaths = [ "basic/negative_decimals.krt" ];
          root_module = "negative_decimals";
          limit = None;
          expected =
            [
              [
                ("A", "-1.50000000000000000000e+00");
                ("B", "-2.50000000000000000000e-01");
              ];
            ];
        } );
    ]
