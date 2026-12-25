module Disassembly exposing (Kind(..), Step, at, carrier, plan)


type Kind
    = Single
    | Screws


type alias Step =
    { first : Int, last : Int, ordinal : Int, name : String, kind : Kind }



-- The jewel carriers leave with their jewels and are only shown in place.


carrier : { a | id : String } -> Bool
carrier part =
    List.member part.id [ "upperSeat", "lowerSeat" ]



-- Group removals without changing the individual tray and CAD numbers.


combine part nextId =
    case ( part.id, nextId ) of
        ( "upperSeat", "upperHole" ) ->
            Just ( Single, "Upper pierced jewel" )

        ( "lowerSeat", "lowerHole" ) ->
            Just ( Single, "Lower pierced jewel" )

        _ ->
            let
                prefix =
                    String.dropRight 1 part.id

                indexed id =
                    String.dropRight 1 id == prefix && String.all Char.isDigit (String.right 1 id)
            in
            if String.endsWith "Bolt" prefix && indexed part.id && indexed nextId then
                Just ( Screws, String.dropRight 2 part.name ++ "s" )

            else
                Nothing


plan : List { a | id : String, number : Int, name : String } -> List Step
plan parts =
    let
        add part ( nextId, steps ) =
            let
                single =
                    Step part.number part.number 0 part.name Single
            in
            case ( steps, combine part nextId ) of
                ( next :: rest, Just ( kind, name ) ) ->
                    if part.number + 1 == next.first then
                        ( part.id, { next | first = part.number, name = name, kind = kind } :: rest )

                    else
                        ( part.id, single :: steps )

                _ ->
                    ( part.id, single :: steps )
    in
    List.foldr add ( "", [] ) parts |> Tuple.second |> List.indexedMap (\i step -> { step | ordinal = i + 1 })


at : Int -> List Step -> Step
at number steps =
    List.filter (\s -> number >= s.first && number <= s.last) steps
        |> List.head
        |> Maybe.withDefault (Step number number number "" Single)
