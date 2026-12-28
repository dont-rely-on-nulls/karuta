type parser_state = {
  remaining : BatSubstring.t;
      (** Text still to be parsed. Generally a suffix of the original input. We
          use a BatSubstring for O(1) slicing. *)
  loc : Location.point;
      (** Current location of the parser relative to the source text. *)
}
(** Type representing an immutable parser state. *)

(** [init filename source] creates an initial parser state given a filename and
    a source string. *)
let init filename source =
  {
    remaining = BatSubstring.all source;
    loc = { filename; coordinate = Location.origin };
  }

type ('a, 'e) parser = parser_state -> ('a * parser_state, 'e) result
(** The parser type. A function taking the current parser state and returning
    either an output and a new state, or an error. *)

(** [l @> r] composes its right argument after its left argument.

    Equivalent to Fun.compose r l.

    @param l a function.
    @param r a function.
    @return the composition of r after l. *)
let ( @> ) : 'a 'b 'c. ('a -> 'b) -> ('b -> 'c) -> 'a -> 'c =
 fun l r -> Fun.compose r l

(** [l @>> r] is the composition of r after l under the Result monad.

    This is a building block used to implement sequential composition of
    parsers. Corresponds to the following parsing expression:

    l r *)
let ( @>> ) :
    'a 'b 'c 'e.
    ('a -> ('b, 'e) result) -> ('b -> ('c, 'e) result) -> 'a -> ('c, 'e) result
    =
 fun prefix suffix state -> Result.bind (prefix state) suffix

(** [replace f] lifts f so it can apply to the output of a parser.

    In categorical terms, this function together with type ('a, 'e) parser form
    a functor.

    Because the grammar does not specify what to do with the results of parsing,
    this function does not correspond to anything in the grammar. *)
let replace :
    'a 's 'b 'e. ('a -> 'b) -> ('a * 's, 'e) result -> ('b * 's, 'e) result =
 fun f -> Result.map (fun (a, s) -> (f a, s))

(** [ifte test consequent alternative] constructs a parser that attempts to
    parse test. On success, the parser commits to parsing consequent afterwards.
    On failure, the parser backtracks and tries alternative instead.

    Corresponds to the following parsing expression:

    test consequent / !test alternative *)
let ifte :
    'a 'b 'c 'et 'ec.
    ('a -> ('b, 'et) result) ->
    ('b -> ('c, 'ec) result) ->
    ('a -> ('c, 'ec) result) ->
    'a ->
    ('c, 'ec) result =
 fun test consequent alternative state ->
  state |> test
  |> Result.fold ~ok:consequent ~error:(fun _ -> alternative state)

(** [l @|| r] constructs a parser that attempts to parse l. On failure, the
    parser backtracks and tries r instead.

    Corresponds to the following parsing expression:

    l / r

    Note that if l is itself a sequential composition and r starts by negating a
    prefix of l, ifte is more efficient. That is, instead of doing this:

    (a \@&& b) \@|| (is_not a \@&& c)

    You should prefer this instead:

    ifte a b c *)
let ( @|| ) l r = ifte l Result.ok r

(** [l @&& r] constructs a parser that attempts to parse l followed by r,
    discarding the output of l.

    Corresponds to the following parsing expression:

    l r *)
let ( @&& ) :
    ('a -> ('b * 'c, 'd) result) ->
    ('c -> ('e, 'd) result) ->
    'a ->
    ('e, 'd) result =
 fun l r -> l @> Result.map snd @>> r

(** [return output] constructs a parser that succeeds without consuming any
    input and outputs its argument.

    Corresponds to the following parsing expression:

    "" *)
let return : 'a 'e. 'a -> ('a, 'e) parser =
 fun output state -> Ok (output, state)

(** A parser succeeds without consuming any input and outputs unit.

    Corresponds to the following parsing expression:

    "" *)
let succeed : 'e. (unit, 'e) parser = return ()

(** [is_not p handler] constructs a parser that attempts to parse p. On success,
    the parser then fails (using handler to construct the error value). On
    failure, the parser backtracks and succeeds without consuming input.

    Corresponds to the following parsing expression:

    !p *)
let is_not :
    'a 'errin 'errout.
    ('a, 'errin) parser ->
    ('a -> Location.coordinate -> parser_state -> 'errout) ->
    (unit, 'errout) parser =
 fun p handler ({ loc = { filename; coordinate = startl }; _ } as state) ->
  state |> ifte p (fun (r, state) -> Error (handler r startl state)) succeed

(** [is p] constructs a parser that attempts to parse p. On success, the parser
    then backtracks and succeeds without consuming input. On failure, the parser
    fails.

    Corresponds to the following parsing expression:

    &p *)
let is : 'a 'e. ('a, 'e) parser -> ('a, 'e) parser =
 fun p state -> state |> p @>> fun (r, _) -> Ok (r, state)

(** [capture f] lifts a function returning a parser so it can apply to a
    successful parser result.

    Because the grammar does not specify what to do with the results of parsing,
    this function does not correspond to anything in the grammar. *)
let capture :
    'a 'b 'e.
    ('a -> ('b, 'e) parser) ->
    'a * parser_state ->
    ('b * parser_state, 'e) result =
 fun f (result, state) -> f result state

(** [maybe p] constructs a parser that attempts to parse p. On success, the
    parser succeeds. On failure, the parser backtracks and succeeds.

    Corresponds to the following parsing expression:

    p? *)
let maybe : 'a 'el 'er. ('a, 'el) parser -> ('a option, 'er) parser =
 fun p -> ifte p (capture @@ Option.some @> return) (return None)

(** [ignoring p] augments a parser to capture the output of a previous parser,
    continue parsing using the state, discard its output and replace it with the
    captured output.

    Because the grammar does not specify what to do with the results of parsing,
    this corresponds to the following parsing expression:

    p *)
let ignoring :
    'a 'b 'e.
    ('a, 'e) parser -> 'b * parser_state -> ('b * parser_state, 'e) result =
 fun p -> capture @@ fun result -> p @&& return result

(** [star p] constructs a parser that attempts to parse p repeatedly for as long
    as it succeeds, accumulating its outputs into a BatFingerTree.

    Corresponds to the following parsing expression:

    p* *)
let star : 'a 'e 'none. ('a, 'e) parser -> ('a FT.t, 'none) parser =
 fun p ->
  let rec loop acc =
    ifte p (capture @@ fun elem -> loop (FT.snoc acc elem)) (return acc)
  in
  loop FT.empty

(** [plus p] constructs a parser that attempts to parse p once, then attempts to
    parse p repeatedly for as long as it succeeds, accumulating its outputs into
    a BatFingerTree.

    Corresponds to the following parsing expression:

    p+

    Which is equivalent to the following parsing expression:

    p p* *)
let plus p =
  p @>> capture @@ fun first -> star p @> replace @@ Fun.flip FT.cons first

open BatSubstring

(** [stride previous current] computes the difference between the substrings
    previous and current.

    Since we always call this using a suffix of the first argument as the second
    argument, for our purposes this is equivalent to computing how many
    characters the parser has advanced. *)
let stride previous current = size previous - size current

(** [some] is a parser that attempts to parse any single character. It fails
    only when there are no more characters to parse.

    Corresponds to the following parsing expression:

    . *)
let some : 'e. (unit, ([> `UnexpectedEOF of Location.point ] as 'e)) parser =
  function
  | { remaining; loc } -> (
      match first remaining with
      | None -> Error (`UnexpectedEOF loc)
      | Some _ ->
          Ok
            ( (),
              {
                remaining = triml 1 remaining;
                loc = { loc with coordinate = Location.step 1 loc.coordinate };
              } ))

(** Grammar rule:

    horizontal_whitespace <- (' ' / '\t')+ *)
let horizontal_whitespace :
    'e.
    (unit, ([> `ExpectedHorizontalWhitespace of Location.point ] as 'e)) parser
    =
 fun { remaining = current; loc } ->
  let remaining = dropl (function ' ' | '\t' -> true | _ -> false) current in
  match stride current remaining with
  | 0 -> Error (`ExpectedHorizontalWhitespace loc)
  | dropped ->
      Ok
        ( (),
          {
            remaining;
            loc = { loc with coordinate = Location.step dropped loc.coordinate };
          } )

(** [literal l] constructs a parser that matches l with the prefix of the
    remaining text.

    Corresponds to terminal parsing expressions. *)
let literal l { remaining; loc } =
  if BatSubstring.is_prefix l remaining then
    Ok
      ( (),
        {
          remaining = triml (String.length l) remaining;
          loc = { loc with coordinate = Location.plus_str l loc.coordinate };
        } )
  else Error (`WrongPrefix (loc, l))

(** Grammar rule:

    newline <- '\n' / '\r\n' *)
let newline = literal "\n" @|| literal "\r\n"

(** Grammar rule:

    colon <- ':' *)
let colon = literal ":"

(** Grammar rule:

    percent <- '%' *)
let percent = literal "%"

(** Grammar rule:

    hash <- '#' *)
let hash = literal "#"

(** Grammar rule:

    comma <- ',' *)
let comma = literal ","

(** Grammar rule:

    period <- '.' *)
let period = literal "."

(** Grammar rule:

    pipe <- '|' *)
let pipe = literal "|"

(** Grammar rule:

    question_mark <- '?' *)
let question_mark = literal "?"

(** Grammar rule:

    left_paren <- '(' *)
let left_paren = literal "("

(** Grammar rule:

    right_paren <- ')' *)
let right_paren = literal ")"

(** Grammar rule:

    left_bracket <- '\[' *)
let left_bracket = literal "["

(** Grammar rule:

    right_bracket <- '\]' *)
let right_bracket = literal "]"

(** Grammar rule:

    left_curly_brace <- '\{' *)
let left_curly_brace = literal "{"

(** Grammar rule:

    right_curly_brace <- '\}' *)
let right_curly_brace = literal "}"

(** Grammar rule:

    holds <- ':-' *)
let holds = literal ":-"

(** Grammar rule:

    line <- newline / (. line / !.) *)
let rec line : 'e. (unit, 'e) parser =
 fun state -> state |> newline @|| ifte some (snd @> line) succeed

(** Grammar rule:

    whitespace <- horizontal_whitespace? (newline whitespace / !newline) *)
let rec whitespace : 'e. (unit, 'e) parser =
 fun state ->
  state
  |> maybe horizontal_whitespace
     @>> snd
     @> ifte newline (snd @> whitespace) succeed

(** [ident_like is_start is_character fallthrough] constructs a parser that
    attempts to parse a sequence of characters where the first character
    satisfies the predicate [is_start], while every other character satisfies
    [is_character]. *)
let ident_like is_start is_character fallthrough { remaining = current; loc } =
  match first current with
  | None -> Error (`UnexpectedEOF loc)
  | Some c when is_start c ->
      let atom, remaining = splitl is_character current in
      let next_loc =
        {
          loc with
          coordinate = Location.step (stride current remaining) loc.coordinate;
        }
      in
      Ok
        ( Location.delimit loc next_loc (to_string atom),
          { remaining; loc = next_loc } )
  | Some _ -> Error (fallthrough loc)

(** Grammar rule:

    atom <- \[a-z\] (\[a-zA-Z0-9\] / '_' / '-')* *)
let atom :
    'e.
    ( string Location.with_location,
      ([> `UnexpectedEOF of Location.point
       | `ExpectedLowercase of Location.point ]
       as
       'e) )
    parser =
  ident_like BatChar.is_lowercase
    (fun c -> BatChar.is_letter c || BatChar.is_digit c || c = '_' || c = '-')
    (fun loc -> `ExpectedLowercase loc)

(** Grammar rule:

    variable <- ('_' / \[A-Z\]) (\[a-zA-Z0-9\] / '_')* *)
let variable :
    'e.
    ( string Location.with_location,
      ([> `ExpectedUppercaseOrUnderscore of Location.point
       | `UnexpectedEOF of Location.point ]
       as
       'e) )
    parser =
  ident_like
    (function
      | '_' -> true | c when BatChar.is_uppercase c -> true | _ -> false)
    (fun c -> BatChar.is_letter c || BatChar.is_digit c || c = '_')
    (fun loc -> `ExpectedUppercaseOrUnderscore loc)

type delimiters = Single of string | OpenClose of string * string

let delimited_chars : delimiters -> (string Location.with_location, 'a) parser =
 fun delimiters { remaining = current; loc } ->
  let split_on str substr =
    let original, start, _ = BatSubstring.base substr in
    Result.bind
      (try Ok (BatString.find_from original start str - start) with
      | Not_found -> Error `UnexpectedEOF
      | Invalid_argument _ ->
          Logger.simply_unreachable
            "The start index comes from the substring we are searching, so it \
             should be valid";
          raise Exit)
    @@ fun size ->
    let capture = BatSubstring.extract original start (Some size) in
    if BatSubstring.contains capture '\n' then Error `UnexpectedNewline
    else
      Ok
        ( BatString.sub original start size,
          BatSubstring.extract original
            (start + size + BatString.length str)
            None )
  in
  let opem, close =
    match delimiters with
    | Single delimiter -> (delimiter, delimiter)
    | OpenClose (opem, close) -> (opem, close)
  in
  if BatSubstring.is_prefix opem current then
    match
      BatSubstring.slice current (BatString.length opem) None |> split_on close
    with
    | Error `UnexpectedEOF -> Error (`UnexpectedEOF loc)
    | Error `UnexpectedNewline -> Error (`WrongPrefix (loc, close))
    | Ok (atom_name, remaining) ->
        let next_loc =
          {
            loc with
            coordinate = Location.step (stride current remaining) loc.coordinate;
          }
        in
        Ok
          ( Location.delimit loc next_loc atom_name,
            { remaining; loc = next_loc } )
  else Error (`WrongPrefix (loc, opem))

(** Grammar rule:

    quoted_atom <- "'" (!"'" !'\n' .)* "'" *)
let quoted_atom :
    'e.
    ( string Location.with_location,
      ([> `WrongPrefix of Location.point * string
       | `UnexpectedEOF of Location.point ]
       as
       'e) )
    parser =
  delimited_chars (Single "'")

(** Grammar rule:

    digits <- \[0-9\]+ *)
let digits :
    'e.
    Location.point ->
    ( string Location.with_location,
      ([> `NotADigit of Location.point | `UnexpectedEOF of Location.point ]
       as
       'e) )
    parser =
 fun startl { remaining = current; loc } ->
  match size current with
  | 0 -> Error (`UnexpectedEOF startl)
  | _ -> (
      let digits, remaining = splitl BatChar.is_digit current in
      let endl =
        {
          loc with
          coordinate = Location.step (stride current remaining) loc.coordinate;
        }
      in
      match to_string digits with
      | "" -> Error (`NotADigit loc)
      | digits ->
          Ok (Location.delimit startl endl digits, { remaining; loc = endl }))

(** Grammar rule:

    signed_digits <- '-'? digits *)
let signed_digits :
    'e.
    ( string Location.with_location,
      ([> `NotADigit of Location.point | `UnexpectedEOF of Location.point ]
       as
       'e) )
    parser =
 fun ({ loc = startl; _ } as state) ->
  state
  |> ifte (literal "-")
       (snd @> digits startl @> replace @@ Location.fmap (( ^ ) "-"))
       (digits startl)

(** Grammar rule:

    integer <- signed_digits *)
let integer :
    'e.
    ( int Location.with_location,
      ([> `NotADigit of Location.point | `UnexpectedEOF of Location.point ]
       as
       'e) )
    parser =
 fun state -> state |> signed_digits @> replace @@ Location.fmap int_of_string

(** [decimal whole] parses the fraction of a decimal whose signed integer part
    is [whole]. The sign must come as text, since -0 and 0 are the same int.
    Values that would round to infinity are rejected: the BEAM has no such
    float.

    Grammar rule:

    decimal <- '.' digits *)
let decimal :
    'e.
    string Location.with_location ->
    ( float Location.with_location,
      ([> `FloatOutOfRange of Location.region
       | `NotADigit of Location.point
       | `UnexpectedEOF of Location.point
       | `WrongPrefix of Location.point * string ]
       as
       'e) )
    parser =
 fun { loc; content = whole } ->
  literal "."
  @&& digits (Location.start_point loc)
  @>> capture
  @@ fun { Location.content = fraction; loc } ->
  let value = float_of_string (whole ^ "." ^ fraction) in
  if Float.is_finite value then return (Location.add_loc value loc)
  else fun _ -> Error (`FloatOutOfRange loc)

(** Grammar rule:

    string <- "\"" (!"\"" !'\n' .)* "\"" *)
let string :
    'e.
    ( string Location.with_location,
      ([> `UnexpectedEOF of Location.point
       | `WrongPrefix of Location.point * string ]
       as
       'e) )
    parser =
  delimited_chars (Single "\"")

(** [list_of ~start_delim ~separator ~end_delim item] constructs a parser with
    the following structure:

    items <- start_delim (end_delim / !end_delim item item_loop)

    item_loop <- separator item item_loop / !(separator item) end_delim *)
let list_of :
    'a 'e.
    start_delim:(unit, 'e) parser ->
    separator:(unit, 'e) parser ->
    end_delim:(unit, 'e) parser ->
    ('a, 'e) parser ->
    ('a FT.t, 'e) parser =
 fun ~start_delim ~separator ~end_delim item ->
  let open FT in
  start_delim
  @&& ifte end_delim (snd @> return empty)
  @@ item @> replace singleton
  @>>
  let rec loop acc =
    ifte
      (separator @&& item @> replace (snoc acc))
      (capture loop)
      (end_delim @&& return acc)
  in
  capture loop

(** Grammar rule:

    func_label <- ((quoted_atom / atom) colon)* (quoted_atom / atom) *)
let func_label :
    'e.
    ( Ast.Expr.func_label Location.with_location,
      ([> `UnexpectedEOF of Location.point
       | `ExpectedLowercase of Location.point
       | `WrongPrefix of Location.point * string ]
       as
       'e) )
    parser =
 fun ({ loc = startl; _ } as state) ->
  state
  |> star ((quoted_atom @|| atom) @>> ignoring colon)
     @>> capture
     @@ fun qualifiers ->
     (quoted_atom @|| atom)
     @>> fun (label_name, ({ loc = endl; _ } as state)) ->
     Ok (Location.delimit startl endl (qualifiers, label_name), state)

type expr_errors =
  [ `ExpectedLowercase of Location.point
  | `FloatOutOfRange of Location.region
  | `UnexpectedEOF of Location.point
  | `NotADigit of Location.point
  | `WrongPrefix of Location.point * string ]

(** Grammar rule:

    expr <- whitespace_and_comments (signed_digits decimal? / !signed_digits
    (variable / !variable (func / !func (string / !string (binary / !binary
    list))))) *)
let rec expr : 'e. (Ast.Expr.t, ([> expr_errors ] as 'e)) parser =
 fun state ->
  state
  |> whitespace_and_comments
     @&& ifte signed_digits
           ( capture @@ fun whole ->
             ifte
               (is @@ literal ".")
               ( capture @@ fun () ->
                 decimal whole @> replace @@ Location.fmap Ast.Expr.float )
               (fun state ->
                 state
                 |> return
                    @@ Location.fmap (int_of_string @> Ast.Expr.integer) whole)
           )
     @@ ifte variable (capture @@ Location.fmap Ast.Expr.variable @> return)
     @@ ifte func (capture @@ Location.fmap Ast.Expr.functorr @> return)
     @@ ifte string (capture @@ Location.fmap Ast.Expr.string @> return)
     @@ ifte binary (capture return)
     @@ list

(** Grammar rule:

    binary_element <- (integer / !integer string) whitespace_and_comments

    binary <- "<<" whitespace_and_comments (binary_element
    whitespace_and_comments ("," whitespace_and_comments binary_element)* )?
    ">>" whitespace_and_comments *)
and binary : 'e. (Ast.Expr.t, ([> expr_errors ] as 'e)) parser =
 (* TODO: earn bits *)
 fun ({ loc = startl; _ } as state) ->
  state
  |> list_of
       ~start_delim:(literal "<<" @&& whitespace_and_comments)
       ~separator:(literal "," @&& whitespace_and_comments)
       ~end_delim:(literal ">>")
       ((ifte integer (capture @@ Location.fmap Ast.Expr.byte @> return)
        @@ string @> replace
        @@ Location.fmap Ast.Expr.text)
       @>> ignoring whitespace_and_comments)
     @>> fun (bin_expr, ({ loc = endl } as state)) ->
     state
     |> whitespace_and_comments
        @&& return (bin_expr |> Ast.Expr.binary |> Location.delimit startl endl)

(** Grammar rule:

    whitespace_and_comments <- whitespace (percent line whitespace_and_comments
    / !percent (hash percent expr whitespace_and_comments / !(hash percent))) *)
and whitespace_and_comments : 'e. (unit, ([> expr_errors ] as 'e)) parser =
 fun state ->
  state
  |> whitespace
     @&& ifte percent (snd @> line @&& whitespace_and_comments)
     @@ ifte (hash @&& percent)
          (snd @> expr @&& whitespace_and_comments)
          succeed

(** Grammar rules:

    list <- left_bracket whitespace_and_comments (right_bracket / !right_bracket
    expr whitespace_and_comments list_tail)

    list_tail <- comma whitespace_and_comments expr whitespace_and_comments
    list_tail / !comma (pipe whitespace_and_comments expr)?
    whitespace_and_comments right_bracket *)
and list : 'e. (Ast.Expr.t, ([> expr_errors ] as 'e)) parser =
 fun ({ loc = startl; _ } as state) ->
  let build_cons (startl : Location.point) (endl : Location.point)
      (prefix : Ast.Expr.t FT.t) (tail : Ast.Expr.t) : Ast.Expr.t =
    FT.fold_right
      (fun acc (elem : Ast.Expr.t) ->
        Location.delimit
          { filename = startl.filename; coordinate = elem.loc.startl }
          endl
          (Ast.Expr.Cons (elem, acc)))
      tail prefix
    |> fun { loc; content } ->
    {
      Location.content;
      loc = { loc with startl = startl.coordinate; endl = loc.endl };
    }
  in
  let nil startl endl = Location.delimit startl endl Ast.Expr.Nil in
  let rec list_tail acc =
    ifte comma
      (snd @> whitespace_and_comments @&& expr @>> capture
      @@ fun elem -> whitespace_and_comments @&& list_tail @@ FT.snoc acc elem)
    @@ maybe (pipe @&& whitespace_and_comments @&& expr)
    @>> ignoring (whitespace_and_comments @&& right_bracket)
    @>> fun (tail_expr, ({ loc = endl; _ } as state)) ->
    Ok
      ( tail_expr
        |> Option.fold ~none:(nil startl endl) ~some:Fun.id
        |> build_cons startl endl acc,
        state )
  in
  state
  |> left_bracket @&& whitespace_and_comments
     @&& ifte right_bracket
           ( snd @> fun ({ loc = endl; _ } as state) ->
             Ok (nil startl endl, state) )
     @@ expr @> replace FT.singleton
     @>> ignoring whitespace_and_comments
     @>> capture list_tail

(** Grammar rules:

    func <- func_label ((&left_bracket / &left_paren) (prolog_elements /
    karuta_elements) / !(&left_bracket / &left_paren))

    single_element <- whitespace_and_comments expr

    karuta_elements <- left_bracket (whitespace_and_comments right_bracket /
    !(whitespace_and_comments right_bracket) single_element
    karuta_elements_loop)

    karuta_elements_loop <- whitespace_and_comments comma expr
    karuta_elements_loop / !(whitespace_and_comments comma expr)
    whitespace_and_comments right_bracket

    prolog_elements <- left_paren (whitespace_and_comments right_paren /
    !(whitespace_and_comments right_paren) single_element prolog_elements_loop)

    prolog_elements_loop <- whitespace_and_comments comma expr
    prolog_elements_loop / !(whitespace_and_comments comma expr)
    whitespace_and_comments right_paren *)
and func :
    'e. (Ast.Expr.func Location.with_location, ([> expr_errors ] as 'e)) parser
    =
 fun ({ loc = startl; _ } as state) ->
  let single_element = whitespace_and_comments @&& expr in
  let karuta_elements =
    list_of ~start_delim:left_bracket
      ~separator:(whitespace_and_comments @&& comma)
      ~end_delim:(whitespace_and_comments @&& right_bracket)
    @@ single_element
  in
  let prolog_elements =
    list_of ~start_delim:left_paren
      ~separator:(whitespace_and_comments @&& comma)
      ~end_delim:(whitespace_and_comments @&& right_paren)
    @@ single_element
  in
  state
  |> func_label @>> capture
     @@ fun label ->
     ifte
       (is left_bracket @|| is left_paren)
       (snd
       @> (prolog_elements @|| karuta_elements)
       @>> fun (args, ({ loc = endl; _ } as state)) ->
       Ok
         ( Location.delimit startl endl
             (Ast.Expr.func Location.(label.content) args),
           state ))
     @@ return (Location.fmap Ast.Expr.atom label)

(* TODO: for the composites below, the location around the result should encompass
   the entire text, not just the first element *)

(** Grammar rule:

    query <- question_mark / !question_mark whitespace_and_comments comma
    whitespace_and_comments func whitespace_and_comments query *)
let query :
    'e.
    Ast.Expr.func Location.with_location ->
    ( Ast.Expr.func Location.with_location FT.t Location.with_location,
      ([> expr_errors ] as 'e) )
    parser =
 fun first_element ->
  let rec query_loop elements =
    ifte question_mark (snd @> return elements)
    @@ whitespace_and_comments @&& comma @&& whitespace_and_comments @&& func
    @>> ignoring whitespace_and_comments
    @> replace (FT.snoc elements)
    @>> capture query_loop
  in
  query_loop (FT.singleton first_element)
  @> replace
  @@ fun l -> Location.add_loc l first_element.loc

(** Grammar rules:

    declaration <- (holds whitespace_and_comments declaration_body)?
    whitespace_and_comments period

    declaration_body <- func whitespace_and_comments (comma
    whitespace_and_comments declaration_body / !comma) *)
let declaration :
    'e.
    Ast.Expr.func Location.with_location ->
    ( Ast.ParserClause.decl Location.with_location,
      ([> expr_errors ] as 'e) )
    parser =
 fun { Location.content = head; loc } ->
  let rec body_loop elements =
    func @>> capture
    @@ fun elem ->
    whitespace_and_comments
    @&& ifte comma
          (snd @> whitespace_and_comments @&& body_loop @@ FT.snoc elements elem)
    @@ return @@ FT.snoc elements elem
  in
  maybe (holds @&& whitespace_and_comments @&& body_loop FT.empty)
  @>> ignoring (whitespace_and_comments @&& period)
  @> replace
       ( Option.fold ~none:FT.empty ~some:Fun.id @> fun body ->
         Location.add_loc { Ast.ParserClause.head; body } loc )

(** Grammar rule:

    clause <- holds whitespace_and_comments directive / !holds func
    whitespace_and_comments (&(question_mark / comma) query / !(question_mark /
    comma) declaration) whitespace_and_comments *)
let rec parser_clause :
    'e. (Ast.ParserClause.t, ([> expr_errors ] as 'e)) parser =
 fun state ->
  state
  |> (ifte holds
        (snd @> whitespace_and_comments @&& directive @> replace
        @@ Location.fmap Ast.ParserClause.directive)
     @@ func @>> capture
     @@ fun first ->
     whitespace_and_comments
     @&& ifte
           (is @@ question_mark @|| comma)
           (snd @> query first @> replace (Location.fmap Ast.ParserClause.query))
           (declaration first @> replace
           @@ Location.fmap Ast.ParserClause.declaration))
     @>> ignoring whitespace_and_comments

(** Grammar rule:

    directive <- func (whitespace_and_comments left_curly_brace top_level
    right_curly_brace whitespace_and_comments)* period whitespace_and_comments
*)
and directive :
    'e.
    ( (Ast.Expr.func Location.with_location
      * Ast.ParserClause.t FT.t Location.with_location FT.t)
      Location.with_location,
      ([> expr_errors ] as 'e) )
    parser =
 fun state ->
  state
  |> func @>> capture
     @@ fun header ->
     star
       (whitespace_and_comments @&& left_curly_brace @&& top_level @>> ignoring
      @@ right_curly_brace @&& whitespace_and_comments)
     @>> ignoring (period @&& whitespace_and_comments)
     @> replace
     @@ fun bodies -> Location.add_loc (header, bodies) Location.(header.loc)

(** Grammar rule:

    top_level <- whitespace_and_comments (clause whitespace_and_comments)* *)
and top_level :
    'e.
    ( Ast.ParserClause.t FT.t Location.with_location,
      ([> expr_errors ] as 'e) )
    parser =
 fun ({ loc = startl; _ } as state) ->
  state
  |> whitespace_and_comments
     @&& star (parser_clause @>> ignoring whitespace_and_comments)
     @>> fun (result, ({ loc = endl; _ } as state)) ->
     Ok (Location.delimit startl endl result, state)

(** Grammar rule:

    start <- top_level !. *)
let parse (filename : string) (source : string) =
  match
    init filename source
    |> top_level @>> capture
       @@ fun file ->
       is_not (is some) (fun () _ ->
           parser_clause @> function
           | Ok _ ->
               Logger.simply_unreachable
                 "If there was a valid parser_clause here it would have been \
                  parsed by top_level already";
               raise Exit
           | Error err -> err (* TODO: rethink possible parser errors. *))
       @&& return file
  with
  | Ok (parsed, _) -> parsed.content
  | Error e ->
      (match e with
      | `ExpectedLowercase { filename; coordinate } ->
          Logger.error
            (Location.double filename coordinate)
            "Expected a lower case letter, but got something else"
      | `FloatOutOfRange region ->
          Logger.error region "This number is too large for a float"
      | `NotADigit { filename; coordinate } ->
          Logger.error
            (Location.double filename coordinate)
            "Expected a digit here, but got something else"
      | `UnexpectedEOF { filename; coordinate } ->
          Logger.error
            (Location.double filename coordinate)
            "File ended, but we expected it to continue; check for unbalanced \
             delimiters starting here"
      | `WrongPrefix ({ coordinate; filename }, expected_prefix) ->
          Logger.error
            {
              filename;
              startl = coordinate;
              endl = Location.plus_str expected_prefix coordinate;
            }
          @@ "We were expecting a \""
          ^ String.escaped expected_prefix
          ^ "\", but got this instead.");
      raise Exit

(** Grammar rule:

    one_expr <- expr whitespace_and_comments !. *)
let one_expr (filename : string) (source : string) =
  match
    init filename source
    |> expr
       @>> ignoring whitespace_and_comments
       @>> capture
       @@ fun file ->
       is_not (is some) (fun () _ ->
           expr @> function
           | Ok _ ->
               Logger.simply_unreachable
                 "If there was a valid expr here it would have been parsed \
                  already";
               raise Exit
           | Error err -> err (* TODO: rethink possible parser errors. *))
       @&& return file
  with
  | Ok (parsed, _) -> parsed
  | Error e ->
      (match e with
      | `ExpectedLowercase { filename; coordinate } ->
          Logger.error
            (Location.double filename coordinate)
            "Expected a lower case letter, but got something else"
      | `FloatOutOfRange region ->
          Logger.error region "This number is too large for a float"
      | `NotADigit { filename; coordinate } ->
          Logger.error
            (Location.double filename coordinate)
            "Expected a digit here, but got something else"
      | `UnexpectedEOF { filename; coordinate } ->
          Logger.error
            (Location.double filename coordinate)
            "File ended, but we expected it to continue; check for unbalanced \
             delimiters starting here"
      | `WrongPrefix ({ coordinate; filename }, expected_prefix) ->
          Logger.error
            {
              filename;
              startl = coordinate;
              endl = Location.plus_str expected_prefix coordinate;
            }
          @@ "We were expecting a \""
          ^ String.escaped expected_prefix
          ^ "\", but got this instead.");
      raise Exit
