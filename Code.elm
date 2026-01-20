module Code exposing (main)

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Http
import Json.Decode as Decode
import Random
import String


main : Program () Model Msg
main =
    Browser.element { init = init, update = update, view = view, subscriptions = \_ -> Sub.none }


type Status
    = Loading
    | Playing
    | Won String


type alias Model =
    { motADeviner : String
    , definitions : List String
    , mot_propose : String
    , message : String
    , statut : Status
    , error : Maybe String
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( { motADeviner = ""
      , definitions = []
      , mot_propose = ""
      , message = ""
      , statut = Loading
      , error = Nothing
      }
    , Random.generate NouveauMot (Random.uniform "house" [ "apple", "banana", "mouse" ])
    )


type Msg
    = NouveauMot String
    | VerifierReponse
    | GetDefinition (Result Http.Error (List String))
    | ChangerReponse String
    | Restart


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NouveauMot mot ->
            ( { model | motADeviner = mot }, Http.get { url = "https://api.dictionaryapi.dev/api/v2/entries/en/" ++ mot, expect = Http.expectJson GetDefinition definitionDecoder } )

        GetDefinition result ->
            case result of
                Ok defs ->
                    ( { model | definitions = defs, statut = Playing }, Cmd.none )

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
            ( { model | statut = Loading, mot_propose = "" }, Random.generate NouveauMot (Random.uniform "apple" [ "banana", "computer", "mountain" ]) )


definitionDecoder : Decode.Decoder (List String)
definitionDecoder =
    Decode.list
        (Decode.field "meanings"
            (Decode.list
                (Decode.field "definitions"
                    (Decode.list
                        (Decode.field "definition" Decode.string)
                    )
                )
            )
        )
        |> Decode.map (List.concat >> List.concat)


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
                        text "Chargement..."

                    Playing ->
                        div []
                            [ h3 [] [ text "Meanings" ]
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
                            [ h2 [ style "color" "green" ] [ text ("BRAVO ! C'était : " ++ word) ]
                            , button [ onClick Restart ] [ text "Rejouer" ]
                            ]
               ]
        )
