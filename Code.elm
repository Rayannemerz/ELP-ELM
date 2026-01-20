module Code exposing (main)

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Http
import Random
import String
import Parser exposing (..)
import Time


main : Program () Model Msg
main =
    Browser.element { init = init, update = update, view = view, subscriptions = subscriptions }


timeLimitSeconds : Int
timeLimitSeconds =
    30


type Status
    = Loading
    | Playing
    | Won String
    | Lost String


type alias Model =
    { motADeviner : String
    , definitions : List String
    , mot_propose : String
    , message : String
    , statut : Status
    , error : Maybe String
    , timeLeft : Int
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( { motADeviner = ""
      , definitions = []
      , mot_propose = ""
      , message = ""
      , statut = Loading
      , error = Nothing
            , timeLeft = timeLimitSeconds
      }
    , Random.generate NouveauMot (Random.uniform "Monkey" [ "apple", "banana", "mouse" , "computer", "mountain" ,"river"] )
    )


type Msg
    = NouveauMot String
    | VerifierReponse
    | GetDefinition (Result Http.Error String)
    | ChangerReponse String
    | Restart
    | Tick Time.Posix


subscriptions : Model -> Sub Msg
subscriptions model =
    case model.statut of
        Playing ->
            Time.every 1000 Tick

        _ ->
            Sub.none


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NouveauMot mot ->
            ( { model
                | motADeviner = mot
                , definitions = []
                , mot_propose = ""
                , error = Nothing
                , statut = Loading
                , timeLeft = timeLimitSeconds
              }
            , Http.get
                { url = "https://api.dictionaryapi.dev/api/v2/entries/en/" ++ mot
                , expect = Http.expectString GetDefinition
                }
            )

        GetDefinition result ->
            case result of
                Ok chain ->
                    case run mainParser chain of
                        Ok defs -> 
                            ( { model | definitions = defs, statut = Playing }, Cmd.none )
                        Err _ ->
                            ( { model | error = Just "Erreur de parsing" }, Cmd.none )

                Err _ ->
                    ( { model | error = Just "Erreur de chargement" }, Cmd.none )

        ChangerReponse val ->
            ( { model | mot_propose = val }, Cmd.none )

        VerifierReponse ->
            if String.toLower (String.trim model.mot_propose) == String.toLower (String.trim model.motADeviner) then
                ( { model | statut = Won model.motADeviner }, Cmd.none )

            else
                ( { model | mot_propose = "" }, Cmd.none )

        Restart ->
            ( { model
                | statut = Loading
                , mot_propose = ""
                , definitions = []
                , error = Nothing
                , timeLeft = timeLimitSeconds
              }
            , Random.generate NouveauMot (Random.uniform "apple" [ "banana", "computer", "mountain" ,"river","monkey","home"]) 
            )

        Tick _ ->
            case model.statut of
                Playing ->
                    if model.timeLeft <= 1 then
                        ( { model | timeLeft = 0, statut = Lost model.motADeviner }, Cmd.none )

                    else
                        ( { model | timeLeft = model.timeLeft - 1 }, Cmd.none )

                _ ->
                    ( model, Cmd.none )


mainParser : Parser (List String)
mainParser =
    Parser.loop [] scannerStep

scannerStep : List String -> Parser (Step (List String) (List String))
scannerStep defs =
    oneOf
    [
        succeed (\def -> Loop (def :: defs)) 
            |. symbol "\"definition\""
            |. spaces
            |. symbol ":"
            |. spaces
            |= parseJsonString
        , end
            |> Parser.map (\_ -> Done (List.reverse defs))
        ,
            chompIf (\_ -> True)
            |> Parser.map (\_ -> Loop defs)
    ]

parseJsonString : Parser String
parseJsonString =
    succeed identity
        |. symbol "\""
        |= Parser.loop "" contenu

contenu : String -> Parser (Step String String)
contenu acc =
    oneOf
    [
        succeed (Done acc)
            |. symbol "\""
        ,
            succeed (\c-> Loop (acc ++ String.fromChar c))
                |. symbol "\\"
                |= oneOf
                    [symbol "\"" |> Parser.map (\_-> '"')
                    , symbol "\\" |> Parser.map (\_-> '\\')
                    , symbol "/" |> Parser.map (\_-> '/')
                    , chompIf (\_ -> True) |> Parser.map (\_-> '?')
                    ]
        ,
            chompWhile (\c-> c /= '"' && c /= '\\')
                |> getChompedString
                |> Parser.map (\s-> Loop (acc ++ s))
    ]


view : Model -> Html Msg
view model =
    div [ style "padding" "20px", style "font-family" "sans-serif" ]
        (h1 [] [ text "Guess It!" ]
            :: (case model.error of
                    Just err ->
                        [ div [ style "color" "red" ] [ text err ] ]

                    Nothing ->
                        []
               )
            ++ [ case model.statut of
                    Loading ->
                        text "Loading..."

                    Playing ->
                        div []
                            [ div [ style "margin" "10px 0", style "font-weight" "bold" ]
                                [ text ("Time left: " ++ String.fromInt model.timeLeft ++ "s") ]
                            , h3 [] [ text "Meanings" ]
                            , ul [] (List.map (\d -> li [] [ text d ]) model.definitions)
                            , div [ style "margin-top" "20px" ]
                                [ label [] [ text "Type in to guess" ]
                                , br [] []
                                , input [ value model.mot_propose, onInput ChangerReponse, style "border" "2px solid black" ] []
                                , button [ onClick VerifierReponse, style "margin-left" "10px" ] [ text "Check" ]
                                ]
                            ]

                    Won word ->
                        div []
                            [ h2 [ style "color" "green" ] [ text ("BRAVO ! The word was : " ++ word) ]
                            , button [ onClick Restart ] [ text "Restart" ]
                            ]

                    Lost word ->
                        div []
                            [ h2 [ style "color" "crimson" ] [ text ("Time's up! The word was: " ++ word) ]
                            , button [ onClick Restart ] [ text "Restart" ]
                            ]
               ]
        )
