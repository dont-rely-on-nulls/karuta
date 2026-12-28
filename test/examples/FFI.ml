let tests : Outcome.t BatMap.String.t =
  BatMap.String.of_list
    [
      ( "FFI",
        {
          Outcome.filepaths = [ "ffi/strings.krt"; "ffi/beam.krt" ];
          root_module = "strings";
          limit = None;
          expected =
            [
              [
                ("ByteCount", "9");
                ("First", "195");
                ("GraphemeCount", "3");
                ("Subject", "\"ü ⛱️\"");
              ];
            ];
        } );
    ]
