module Format exposing (fixed, hours, two)


two : Int -> String
two n =
    String.padLeft 2 '0' (String.fromInt n)


hours : Float -> String
hours seconds =
    let
        minutes =
            floor seconds // 60
    in
    String.fromInt (minutes // 60) ++ "h " ++ two (modBy 60 minutes) ++ "m"


fixed : Int -> Float -> String
fixed digits value =
    let
        scale =
            toFloat (10 ^ digits)

        n =
            round (abs value * scale)

        sign =
            if value < 0 && n > 0 then
                "−"

            else
                ""

        whole =
            n // (10 ^ digits)

        frac =
            modBy (10 ^ digits) n
    in
    sign
        ++ String.fromInt whole
        ++ (if digits == 0 then
                ""

            else
                "." ++ String.padLeft digits '0' (String.fromInt frac)
           )
