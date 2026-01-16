module Projet exposing (main)

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onInput, onClick)

-- MODEL
type alias Model =
    { query : String
    , guessedCities : List String
    , allCities : List String
    , gameStarted : Bool
    }

init : Model
init =
    { query = ""
    , guessedCities = []
    , allCities = [ "Paris", "Lyon", "Marseille", "Lille", "Bordeaux", "Toulouse", "Nantes", "Nice" ]
    , gameStarted = False
    }

-- UTILS
capitalize : String -> String
capitalize str =
    case String.uncons str of
        Nothing -> ""
        Just (first, rest) -> String.cons (Char.toUpper first) (String.toLower rest)

-- UPDATE
type Msg
    = ChangeQuery String
    | StartGame

update : Msg -> Model -> Model
update msg model =
    case msg of
        StartGame ->
            { model | gameStarted = True }

        ChangeQuery newQuery ->
            let
                capQuery = capitalize (String.trim newQuery)
                isCorrect = List.member capQuery model.allCities
                isNew = not (List.member capQuery model.guessedCities)
            in
            if isCorrect && isNew then
                { model | guessedCities = capQuery :: model.guessedCities, query = "" }
            else
                { model | query = newQuery }

-- VIEW
view : Model -> Html Msg
view model =
    div [ style "font-family" "Arial, sans-serif", style "max-width" "800px", style "margin" "0 auto", style "padding" "20px" ]
        [ div [ style "display" "flex", style "justify-content" "space-between", style "border-bottom" "2px solid #ccc", style "padding-bottom" "10px" ]
            [ img [ src "https://www.insa-lyon.fr/sites/www.insa-lyon.fr/files/logo-coul.jpg", style "height" "40px" ] []
            , div [ style "font-weight" "bold", style "font-size" "24px" ] [ text "Punk Hazard" ]
            ]
        , div [ style "text-align" "center", style "margin" "20px 0" ]
            [ if not model.gameStarted then
                button [ onClick StartGame, style "background" "#28a745", style "color" "white", style "padding" "15px 30px", style "font-size" "20px", style "border" "none", style "cursor" "pointer" ] [ text "Démarrer le Quiz" ]
              else
                div []
                    [ div [ style "background" "#ffff99", style "padding" "15px", style "margin-bottom" "20px" ]
                        [ text ("Score: " ++ String.fromInt (List.length model.guessedCities) ++ " / " ++ String.fromInt (List.length model.allCities)) ]
                    , input [ placeholder "Write your answer...", value model.query, onInput ChangeQuery, style "width" "100%", style "padding" "15px", style "font-size" "18px" ] []
                    ]
            ]
        , div [ style "display" "grid", style "grid-template-columns" "repeat(4, 1fr)", style "gap" "10px" ]
            (List.map (\city -> 
                let isGuessed = List.member city model.guessedCities
                in div [ style "padding" "10px", style "border" "1px solid #ddd", style "background" (if isGuessed then "#d4edda" else "#eee") ] 
                       [ text (if isGuessed then city else "???") ]
            ) model.allCities)
        ]

main =
    Browser.sandbox { init = init, update = update, view = view }
