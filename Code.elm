import Code exposing(..)
import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onInput)
import Json.Decode as Decode exposing (Decoder)
import Random
import Http



main : Program ()
main =
  Browser.element { init = init, update = update, view = view, subscriptions = \_->Sub.none}

type Maybe a = Just a | Nothing
type Status = Loading | Playing | Won String
type Result error value = Ok value | Err error

type alias Model =
    {wordToGuess: String
    ,definitions: List String
    ,mot_propose: String
    ,message: String
    ,statut: Status
    ,error : Maybe String }

init: ()->(Model,Cmd Msg)
init _ =
    ({motADeviner=""
    ,definitions=[]
    ,mot_propose="",
    statut=Loading
    ,error = Nothing}
    ,Random.generate NewWordSelected (Random.uniform "house" ["apple", "banana", "mouse"])
    )
type Msg = 
    NouveauMot String | VerifierReponse | GetDefinition (Result Http.Error (List String)) | ChangerReponse String | Recommencer

update: Msg -> Model -> (Model, Cmd Msg)
update msg model= case msg of
    NouveauMot mot -> ({model | motADeviner=mot},Http.get {url = "https://api.dictionaryapi.dev/api/v2/entries/en/" ++ mot, expect = Http.expectJson GetDefinition definitionDecoder})
    GetDefinition result ->
        case result of 
            Ok defs -> ({model | definitions=defs,status=Playing }, Cmd.none)
            Err _ -> ({ model | error = Just "Erreur de chargement"}, Cmd.none)
    ChangerReponse val ->  ({model| reponse = val}, Cmd.None)
    VerifierReponse -> 
        if String.toLower (String.trim model.mot_propose) == String.toLower (String.trim model.wordToGuess) then
            ({model | status = Won model.wordToGuess}, Cmd None)
        else 
