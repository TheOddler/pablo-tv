module Time.Util exposing (..)

import List.Extra as List
import Time


max : Time.Posix -> Time.Posix -> Time.Posix
max x y =
    if Time.posixToMillis x >= Time.posixToMillis y then
        x

    else
        y


maximum : List Time.Posix -> Maybe Time.Posix
maximum =
    List.maximumBy Time.posixToMillis


maxMaybe : Maybe Time.Posix -> Maybe Time.Posix -> Maybe Time.Posix
maxMaybe x y =
    case ( x, y ) of
        ( Just x_, Just y_ ) ->
            Just <| max x_ y_

        ( Nothing, y_ ) ->
            y_

        ( x_, _ ) ->
            x_


maybePosixToMillis : Maybe Time.Posix -> Int
maybePosixToMillis time =
    case time of
        Nothing ->
            0

        Just t ->
            Time.posixToMillis t
