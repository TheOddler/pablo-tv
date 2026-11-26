module Html.Util exposing (..)

import Html exposing (..)


{-| A non-breaking space. elm-html doesn't support escape sequences like `text "&nbsp"`, so use this instead
-}
nbsp : Html msg
nbsp =
    text "\u{00A0}"


{-| A left-to-right marker, useful for when using `direction: rtl;` in css.
-}
lrm : Html msg
lrm =
    text "\u{200E}"
