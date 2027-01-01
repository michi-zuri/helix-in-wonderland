module Chapter.Curiouser exposing (Model, Msg(..), Swap, Trick(..), init, isUnlocked, lifetime, swappable, total, update, view, wrongPositions)

{-| Chapter 5, "Curiouser and Curiouser": Helix's `r` (replace), `f`
(find a character) and the `g` jumps (#146).

Alice, grown tall after the cake, writes down the address for the boots she
will send her feet. A little mouse keeps swapping one of its letters for a
wrong one; the player gets there and puts it right with `r` and the right
letter before the mouse runs off with it. A letter the mouse got away with
stays wrong, without a clock, and must still be fixed.

Stages bring in one way to get there at a time, each with wrong letters
placed so that way is the quick one: close by (`h l`, then `r`), further
along the line (`f` + letter, `;`, `r`), on another line (`gg ge gh gl`),
anywhere (`g.`, which jumps to the mouse's latest swap, a real change to
the text). The mouse only ever swaps letters the player can type by now
(`swappable`), and only for others of them, so every fix is a known key.

The text is only ever changed by `r` and the mouse, so it keeps its length
and every position can be compared with the address (`wrongPositions`).

-}

import Chapter.Contract as Contract exposing (Context, Effect(..), Sound(..))
import Chapter.Story as Story exposing (Story)
import Difficulty exposing (Difficulty(..))
import Editor.Core as Core exposing (Command(..))
import Editor.Session as Session exposing (Session)
import Editor.View
import Html exposing (Html)
import Html.Attributes as A
import Html.Lazy
import Pixel.Sprite as Sprite
import Pixel.Sprites as Sprites
import Random
import Speaker exposing (Speaker(..))
import Svg exposing (Svg)
import Svg.Attributes as SA
import Texts exposing (Texts)
import Ui.Dialog as Dialog
import Ui.DifficultyChoice as DifficultyChoice exposing (Choice)


file : String
file =
    "05_address.txt"



-- TUNING


{-| How long a wrong letter waits to be fixed before the mouse runs off
with it, in milliseconds.
-}
lifetime : Difficulty -> Float
lifetime difficulty =
    case difficulty of
        Easy ->
            15000

        Challenge ->
            8000

        Mad ->
            4500


{-| How many letters the mouse swaps in the whole chapter.
-}
total : Difficulty -> Int
total difficulty =
    case difficulty of
        Easy ->
            12

        Challenge ->
            16

        Mad ->
            20


{-| In the last milliseconds before the mouse runs off, the letter blinks.
-}
hurryMilliseconds : Float
hurryMilliseconds =
    2000


{-| The pause before the next swap.
-}
gapMilliseconds : Float
gapMilliseconds =
    1000


{-| The letters typed by chapter 5: the home row and `e c i` (chapter 4).
`j` is left out: in Insert mode elsewhere it starts `j k`.
-}
swappable : List Char
swappable =
    String.toList "asdfghklec" ++ [ 'i' ]


{-| Where the mouse swaps a letter, so that one way of getting there is the
quick one.
-}
type Trick
    = Near
    | Find
    | OtherLine
    | LastChange


{-| How much of the chapter each stage takes, in order; the rest is the
last stage, anywhere (`g.`).
-}
stages : List ( Float, Trick )
stages =
    [ ( 0.25, Near ), ( 0.5, Find ), ( 0.75, OtherLine ) ]



-- MODEL


type alias Model =
    { story : Story
    , choice : Choice
    , difficulty : Maybe Difficulty
    , goal : String
    , session : Session
    , seed : Random.Seed
    , clock : Float
    , spawned : Int
    , swaps : List Swap
    , fixed : Int
    , escaped : Int
    , leftWrong : List Int
    , untilNext : Float
    , marks : List Mark
    , finished : Bool
    }


{-| A letter the mouse swapped, with the clock running.
-}
type alias Swap =
    { index : Int
    , position : Int
    , age : Float
    , trick : Trick
    }


{-| What the editor draws over wrong letters. Kept in the model and changed
only when something changes, so the editor is not drawn again every frame.
-}
type alias Mark =
    { position : Int, text : Char, class : String }


init : Random.Seed -> Model
init seed =
    { story =
        Story.begin (Dialog.say Narrator (.curiouser >> .intro1))
            [ Dialog.say Alice (.curiouser >> .intro2)
            , Dialog.say Narrator (.curiouser >> .intro3)
            , Dialog.say Narrator (.curiouser >> .intro4)
            ]
    , choice = DifficultyChoice.start 0
    , difficulty = Nothing
    , goal = ""
    , session = Session.start ""
    , seed = seed
    , clock = 0
    , spawned = 0
    , swaps = []
    , fixed = 0
    , escaped = 0
    , leftWrong = []
    , untilNext = gapMilliseconds
    , marks = []
    , finished = False
    }


{-| Every position where the text isn't the address.
-}
wrongPositions : Model -> List Int
wrongPositions model =
    List.map2 Tuple.pair
        (String.toList model.goal)
        (String.toList (Core.toString (Session.buffer model.session)))
        |> List.indexedMap
            (\index ( wanted, actual ) ->
                if wanted /= actual then
                    Just index

                else
                    Nothing
            )
        |> List.filterMap identity


goalCharAt : Model -> Int -> Maybe Char
goalCharAt model position =
    String.slice position (position + 1) model.goal |> String.toList |> List.head


textCharAt : Model -> Int -> Maybe Char
textCharAt model position =
    Core.toString (Session.buffer model.session)
        |> String.slice position (position + 1)
        |> String.toList
        |> List.head


{-| The stage of the swap with this index.
-}
stageOf : Difficulty -> Int -> Trick
stageOf difficulty index =
    let
        progress =
            toFloat index / toFloat (total difficulty)
    in
    stages
        |> List.filter (\( until, _ ) -> progress < until)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault LastChange


{-| How many wrong letters the mouse keeps going at once: two at the end
on mad.
-}
atOnce : Difficulty -> Int -> Int
atOnce difficulty index =
    if difficulty == Mad && stageOf difficulty index == LastChange then
        2

    else
        1



-- UPDATE


type Msg
    = KeyPressed String
    | Frame Float


update : Context -> Msg -> Model -> ( Model, List Effect )
update context msg model =
    case msg of
        KeyPressed key ->
            case Story.hear context.texts key model.story of
                Story.NotTalking ->
                    if Story.isPlaying model.story then
                        case model.difficulty of
                            Just _ ->
                                fix key model

                            Nothing ->
                                choose context.texts key model

                    else
                        ( model, [] )

                Story.Swallowed ->
                    ( model, [] )

                Story.Advanced story ->
                    ( { model | story = story }, [ PlaySound TickSound ] )

                Story.IntroOver story ->
                    ( { model | story = story, choice = DifficultyChoice.start model.clock }, [] )

                Story.OutroOver story ->
                    ( { model | story = story }, [ Finish (score model) ] )

        Frame milliseconds ->
            { model | clock = model.clock + milliseconds, story = Story.tick milliseconds model.story }
                |> flow milliseconds


{-| Picking the difficulty fixes the address in the language of the moment.
-}
choose : Texts -> String -> Model -> ( Model, List Effect )
choose texts key model =
    case DifficultyChoice.press model.clock key model.choice of
        DifficultyChoice.Moved choice ->
            ( { model | choice = choice }, [ PlaySound TickSound ] )

        DifficultyChoice.Picked difficulty ->
            let
                session =
                    Session.start texts.curiouser.address
            in
            ( { model
                | difficulty = Just difficulty
                , session = session
                , goal = Core.toString (Session.buffer session)
              }
            , [ PlaySound PickupSound ]
            )

        DifficultyChoice.Unchanged ->
            ( model, [] )


{-| Moving, counts, the `g` jumps, `f`, `;` and `r`. `gw` stays locked:
its selection would make `r` change a whole word.
-}
isUnlocked : Command -> Bool
isUnlocked command =
    case command of
        GotoLineNumber _ ->
            True

        FindChar _ _ ->
            True

        ReplaceWith _ ->
            True

        _ ->
            List.member command
                [ MoveLeft
                , MoveRight
                , MoveDown
                , MoveUp
                , MoveLineDown
                , MoveLineUp
                , GotoLineStart
                , GotoLineEnd
                , GotoFirstNonWhitespace
                , GotoFileStart
                , GotoLastLine
                , GotoLastModification
                , CollapseSelection
                ]


fix : String -> Model -> ( Model, List Effect )
fix key model =
    if model.finished then
        ( model, [] )

    else
        case Session.press isUnlocked key model.session of
            Session.Ran ran ->
                checkFixed { model | session = ran.session }
                    |> andThen finishIfDone

            Session.Waiting session ->
                ( { model | session = session }, [] )

            Session.Locked session ->
                ( { model | session = session }, [ ShowToast .notYet, PlaySound ErrorSound ] )

            Session.Ignored session ->
                ( { model | session = session }, [] )


andThen : (Model -> ( Model, List Effect )) -> ( Model, List Effect ) -> ( Model, List Effect )
andThen next ( model, effects ) =
    next model |> Tuple.mapSecond ((++) effects)


{-| Swaps that are right again count as fixed; letters the mouse got away
with that are right again are off the list.
-}
checkFixed : Model -> ( Model, List Effect )
checkFixed model =
    let
        wrong =
            wrongPositions model

        ( stillWrong, nowRight ) =
            List.partition (\swap -> List.member swap.position wrong) model.swaps

        next =
            { model
                | swaps = stillWrong
                , fixed = model.fixed + List.length nowRight
                , leftWrong = List.filter (\position -> List.member position wrong) model.leftWrong
                , untilNext =
                    if List.isEmpty nowRight then
                        model.untilNext

                    else
                        max model.untilNext gapMilliseconds
            }
                |> withMarks
    in
    ( next
    , if List.isEmpty nowRight then
        []

      else
        [ PlaySound CorrectSound ]
    )


{-| Time passing: wrong letters age and the mouse runs off with them, it
swaps new ones, and when the address is right after the last swap the
closing story starts.
-}
flow : Float -> Model -> ( Model, List Effect )
flow milliseconds model =
    case model.difficulty of
        Just difficulty ->
            if Story.isPlaying model.story && not model.finished then
                let
                    aged =
                        List.map (\swap -> { swap | age = swap.age + milliseconds }) model.swaps

                    ( gone, staying ) =
                        List.partition (\swap -> swap.age > lifetime difficulty) aged

                    hurryAt =
                        lifetime difficulty - hurryMilliseconds

                    startedHurrying =
                        List.any (\swap -> swap.age > hurryAt && swap.age - milliseconds <= hurryAt) staying

                    next =
                        { model
                            | swaps = staying
                            , escaped = model.escaped + List.length gone
                            , leftWrong = model.leftWrong ++ List.map .position gone
                            , untilNext =
                                if List.isEmpty gone then
                                    model.untilNext - milliseconds

                                else
                                    gapMilliseconds
                        }

                    marked =
                        if List.isEmpty gone && not startedHurrying then
                            next

                        else
                            withMarks next

                    escapeEffects =
                        if List.isEmpty gone then
                            []

                        else
                            [ PlaySound ErrorSound, ShowToast (.curiouser >> .escaped) ]
                in
                spawn difficulty marked |> Tuple.mapSecond ((++) escapeEffects) |> andThen finishIfDone

            else
                ( model, [] )

        Nothing ->
            ( model, [] )


spawn : Difficulty -> Model -> ( Model, List Effect )
spawn difficulty model =
    if model.spawned < total difficulty && model.untilNext <= 0 && List.length model.swaps < atOnce difficulty model.spawned then
        let
            trick =
                stageOf difficulty model.spawned

            ( placed, seed ) =
                Random.step (place trick model) model.seed
        in
        case placed of
            Just ( position, letter ) ->
                let
                    newStage =
                        model.spawned == 0 || trick /= stageOf difficulty (model.spawned - 1)
                in
                ( { model
                    | swaps = model.swaps ++ [ { index = model.spawned, position = position, age = 0, trick = trick } ]
                    , session = Session.replaceChar position letter model.session
                    , spawned = model.spawned + 1
                    , untilNext = gapMilliseconds
                    , seed = seed
                  }
                    |> withMarks
                , PlaySound TickSound
                    :: (if newStage then
                            [ ShowToast (.curiouser >> .newTrick >> (\newTrick -> newTrick (keysOf trick))) ]

                        else
                            []
                       )
                )

            Nothing ->
                ( { model | untilNext = gapMilliseconds, seed = seed }, [] )

    else
        ( model, [] )


{-| Where the mouse swaps a letter, and the wrong letter it puts there. Only
right letters the player can type are swapped, never the one under the
cursor. For `f`, the wrong letter doesn't come up between the cursor and
it, so `f` and that letter lands on it straight away.
-}
place : Trick -> Model -> Random.Generator (Maybe ( Int, Char ))
place trick model =
    let
        text =
            Core.toString (Session.buffer model.session)

        cursor =
            Core.head (Session.buffer model.session)

        lineOf position =
            String.left position text |> String.indexes "\n" |> List.length

        taken =
            List.map .position model.swaps ++ model.leftWrong

        candidates =
            List.map2 Tuple.pair (String.toList model.goal) (String.toList text)
                |> List.indexedMap (\index ( wanted, actual ) -> ( index, wanted, actual ))
                |> List.filter (\( index, wanted, actual ) -> wanted == actual && List.member wanted swappable && index /= cursor && not (List.member index taken))
                |> List.map (\( index, _, _ ) -> index)

        fits position =
            case trick of
                Near ->
                    lineOf position == lineOf cursor && abs (position - cursor) <= 3

                Find ->
                    lineOf position == lineOf cursor && position - cursor >= 4

                OtherLine ->
                    lineOf position /= lineOf cursor

                LastChange ->
                    abs (position - cursor) >= 6

        -- With nothing ahead on the cursor's line, `f` still gets there
        -- across lines, as in Helix.
        nearlyFits position =
            trick == Find && position - cursor >= 4

        preferred =
            case ( List.filter fits candidates, List.filter nearlyFits candidates ) of
                ( [], [] ) ->
                    candidates

                ( [], nearly ) ->
                    nearly

                ( fitting, _ ) ->
                    fitting

        letterFor position =
            let
                others =
                    List.filter (\letter -> Just letter /= goalCharAt model position) swappable

                between =
                    String.slice (cursor + 1) position text |> String.toList

                clear =
                    List.filter (\letter -> not (List.member letter between)) others
            in
            case ( trick, clear, others ) of
                ( Find, first :: rest, _ ) ->
                    Random.uniform first rest

                ( _, _, first :: rest ) ->
                    Random.uniform first rest

                _ ->
                    Random.constant 'a'
    in
    case preferred of
        first :: rest ->
            Random.uniform first rest
                |> Random.andThen (\position -> letterFor position |> Random.map (\letter -> Just ( position, letter )))

        [] ->
            Random.constant Nothing


finishIfDone : Model -> ( Model, List Effect )
finishIfDone model =
    case model.difficulty of
        Just difficulty ->
            if not model.finished && model.spawned >= total difficulty && List.isEmpty model.swaps && List.isEmpty (wrongPositions model) && Story.isPlaying model.story then
                ( { model
                    | finished = True
                    , story =
                        Story.conclude (Dialog.say Narrator (.curiouser >> .finale1))
                            [ Dialog.say Alice (.curiouser >> .finale2) ]
                  }
                , [ PlaySound PickupSound ]
                )

            else
                ( model, [] )

        Nothing ->
            ( model, [] )


withMarks : Model -> Model
withMarks model =
    let
        hurryAt =
            lifetime (Maybe.withDefault Easy model.difficulty) - hurryMilliseconds

        classAt position =
            case List.filter (\swap -> swap.position == position) model.swaps of
                swap :: _ ->
                    if swap.age > hurryAt then
                        "wrong-letter hurry"

                    else
                        "wrong-letter"

                [] ->
                    "wrong-letter still"
    in
    { model
        | marks =
            wrongPositions model
                |> List.map
                    (\position ->
                        { position = position
                        , text = textCharAt model position |> Maybe.withDefault ' '
                        , class = classAt position
                        }
                    )
    }


{-| The keys a stage teaches, for the toast.
-}
keysOf : Trick -> String
keysOf trick =
    case trick of
        Near ->
            "r"

        Find ->
            "f ;"

        OtherLine ->
            "gg ge gh gl"

        LastChange ->
            "g."


{-| The difficulty sets the most tarts there are (easy 1, challenge 2,
mad 3); letters the mouse got away with can cost some of them.
-}
score : Model -> Contract.Score
score model =
    let
        difficulty =
            Maybe.withDefault Easy model.difficulty

        forMisses =
            if model.escaped <= 1 then
                3

            else if model.escaped <= 3 then
                2

            else
                1
    in
    { tarts = min (Difficulty.tarts difficulty) forMisses
    , stats =
        [ { label = .results >> .difficulty, value = \texts -> Difficulty.name texts difficulty }
        , { label = .curiouser >> .fixed, value = \_ -> String.fromInt model.fixed ++ "/" ++ String.fromInt (total difficulty) }
        , { label = .results >> .keystrokes, value = \_ -> String.fromInt (Session.keystrokes model.session) }
        ]
    }



-- VIEW


view : Context -> Model -> Contract.View msg
view context model =
    Story.instructions model.story (scene context model)


{-| Everything the chapter shows; `view` holds back the instructions while
the opening story plays. Until the difficulty is picked, the address
follows the language setting.
-}
scene : Context -> Model -> Contract.View msg
scene context model =
    let
        session =
            if model.difficulty == Nothing then
                Session.start context.texts.curiouser.address

            else
                model.session

        buffer =
            Session.buffer session
    in
    { stage =
        Html.div [ A.class "stage-scene" ]
            [ Html.Lazy.lazy viewBanner (List.length model.swaps)
            , Html.Lazy.lazy2 viewText session model.marks
            , if model.difficulty == Nothing && Story.isPlaying model.story then
                DifficultyChoice.view
                    { texts = context.texts
                    , title = context.texts.curiouser.chooseTitle
                    , hint = context.texts.curiouser.chooseHint
                    , info = difficultyInfo context.texts
                    }
                    model.choice

              else
                Html.text ""
            , Story.view context.texts model.story
            ]
    , panel = viewPanel context.texts model
    , status =
        { mode = Editor.View.modeName buffer
        , file = file
        , pendingKeys = String.join " " (Session.recentKeys session)
        , position = Editor.View.position buffer
        }
    }


viewText : Session -> List Mark -> Html msg
viewText session marks =
    Editor.View.viewWith { labels = [], marks = marks } (Session.buffer session)


difficultyInfo : Texts -> Difficulty -> String
difficultyInfo texts difficulty =
    case difficulty of
        Easy ->
            texts.curiouser.easyInfo

        Challenge ->
            texts.curiouser.challengeInfo

        Mad ->
            texts.curiouser.madInfo


{-| The one hint that helps right now: `r` just changed more than one
letter, the letters left to fix at the end, or the latest stage's way there.
-}
hint : Texts -> Difficulty -> Model -> String
hint texts difficulty model =
    let
        wrong =
            wrongPositions model

        byPlayer =
            List.filter (\position -> not (List.member position (List.map .position model.swaps ++ model.leftWrong))) wrong
    in
    if not (List.isEmpty byPlayer) then
        texts.curiouser.hintOverwrote

    else if model.spawned >= total difficulty && List.isEmpty model.swaps && not (List.isEmpty wrong) then
        texts.curiouser.hintCleanUp

    else
        case stageOf difficulty (max 0 (model.spawned - 1)) of
            Near ->
                texts.curiouser.hintNear

            Find ->
                texts.curiouser.hintFind

            OtherLine ->
                texts.curiouser.hintLines

            LastChange ->
                texts.curiouser.hintLastChange


viewPanel : Texts -> Model -> Html msg
viewPanel texts model =
    case model.difficulty of
        Nothing ->
            Html.div [ A.class "panel-content" ]
                [ Html.p [ A.class "big" ] [ Html.text texts.curiouser.chooseTitle ]
                , Html.p [] [ Html.text texts.curiouser.chooseHint ]
                ]

        Just difficulty ->
            Html.div [ A.class "panel-content" ]
                [ Html.span [ A.class "eyebrow" ] [ Html.text (Difficulty.name texts difficulty) ]
                , Html.p [ A.class "big" ] [ Html.text (hint texts difficulty model) ]
                , Html.div [ A.class "stats" ]
                    [ Html.span [] [ Html.text texts.curiouser.fixed, Html.b [] [ Html.text (String.fromInt model.fixed ++ "/" ++ String.fromInt (total difficulty)) ] ]
                    ]
                ]


{-| Alice, grown tall, at the table; the mouse beside the address while it
is swapping.
-}
viewBanner : Int -> Svg msg
viewBanner swapping =
    Svg.svg [ SA.viewBox "0 0 320 56", SA.class "banner" ]
        [ Svg.rect [ SA.width "320", SA.height "56", SA.fill "#4a3060" ] []
        , Svg.rect [ SA.y "44", SA.width "320", SA.height "12", SA.fill "#5a3d73" ] []
        , Svg.rect [ SA.x "60", SA.y "34", SA.width "80", SA.height "10", SA.fill "#f4ead2" ] []
        , Sprite.viewAt { x = 200, y = 0, pixelSize = 2.3 } Sprites.alice
        , if swapping > 0 then
            Sprite.viewAt { x = 110, y = 22, pixelSize = 2 } Sprites.mouse

          else
            Sprite.viewAt { x = 20, y = 32, pixelSize = 2 } Sprites.mouse
        ]
