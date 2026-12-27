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
                ("ByteCount", "7");
                ("First", "32");
                ("GraphemeCount", "2");
                ("Subject", "\" \\x{26F1}\\x{FE0F}\"");
              ];
            ];
        } );
    ]
