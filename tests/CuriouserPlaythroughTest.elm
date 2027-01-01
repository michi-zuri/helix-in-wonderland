module CuriouserPlaythroughTest exposing (suite)

{-| Play chapter 5: fix the letters the mouse swaps, with `r`, `f` and the
`g` jumps, through the real chapter (#146).
-}

import Chapter.Contract exposing (Context)
import Chapter.Curiouser as Curiouser exposing (Trick(..))
import Difficulty exposing (Difficulty(..))
import Editor.Core as Core
import Editor.Session as Session
import Expect
import Keyboard.Layout exposing (Layout(..))
import Language exposing (Language(..))
import Playthrough exposing (Run)
import Random
import Test exposing (Test, describe, test)
import Texts


context : Context
context =
    { texts = Texts.forLanguage English, layout = UsQwerty }


press : List String -> Run Curiouser.Model -> Run Curiouser.Model
press keys =
    Playthrough.sendAll (Curiouser.update context) (List.map Curiouser.KeyPressed keys)


wait : Float -> Run Curiouser.Model -> Run Curiouser.Model
wait milliseconds =
    Playthrough.sendAll (Curiouser.update context) (List.repeat (round (milliseconds / 50)) (Curiouser.Frame 50))


{-| Read the story, then pick "1" easy, "2" challenge or "3" mad.
-}
start : String -> Run Curiouser.Model
start difficulty =
    Playthrough.start (Curiouser.init (Random.initialSeed 4))
        |> press (List.repeat 12 "Enter")
        |> press [ difficulty ]


text : Run Curiouser.Model -> String
text run =
    Core.toString (Session.buffer run.model.session)


cursor : Run Curiouser.Model -> Int
cursor run =
    Core.head (Session.buffer run.model.session)


charAt : Int -> String -> String
charAt position string =
    String.slice position (position + 1) string


lineOf : Int -> String -> Int
lineOf position string =
    String.left position string |> String.indexes "\n" |> List.length


lineStarts : String -> List Int
lineStarts string =
    0 :: List.map ((+) 1) (String.indexes "\n" string)


columnOf : Int -> String -> Int
columnOf position string =
    position - (lineStarts string |> List.filter (\lineStart -> lineStart <= position) |> List.maximum |> Maybe.withDefault 0)


{-| Keys that get from the cursor onto `target` with what the chapter
teaches: `h l` close by, `f` and a letter when it lands there, `gg ge` or
`j k` to another line and `gh` to its start, `g.` to the latest swap.
-}
keysTo : Int -> Run Curiouser.Model -> List String
keysTo target run =
    let
        current =
            text run

        from =
            cursor run

        lastLine =
            List.length (lineStarts current) - 2

        alongTheLine origin =
            let
                letter =
                    charAt target current

                firstAfter =
                    String.indexes letter (String.dropLeft (origin + 1) current) |> List.head |> Maybe.map ((+) (origin + 1))
            in
            if target == origin then
                []

            else if target < origin then
                List.repeat (origin - target) "h"

            else if firstAfter == Just target && target - origin > 3 then
                [ "f", letter ]

            else
                List.repeat (target - origin) "l"

        toLine =
            let
                targetLine =
                    lineOf target current

                fromLine =
                    lineOf from current
            in
            if targetLine == 0 then
                [ "g", "g" ]

            else if targetLine == lastLine then
                [ "g", "e" ]

            else if targetLine > fromLine then
                List.repeat (targetLine - fromLine) "j" ++ [ "g", "h" ]

            else
                List.repeat (fromLine - targetLine) "k" ++ [ "g", "h" ]

        lineStart =
            target - columnOf target current
    in
    if lineOf target current == lineOf from current then
        alongTheLine from

    else
        toLine ++ alongTheLine lineStart


{-| Put one wrong letter right: get there, `;`, `r` and the letter.
-}
fixKeys : Int -> List String -> Run Curiouser.Model -> List String
fixKeys target moves run =
    moves ++ [ ";", "r", charAt target run.model.goal ]


{-| A player who fixes every wrong letter as soon as it shows. In the last
stage they use `g.`, which goes to the latest swap.
-}
fixAll : Int -> Run Curiouser.Model -> Run Curiouser.Model
fixAll stepsLeft run =
    if stepsLeft <= 0 || Playthrough.finishedWith run /= Nothing then
        run

    else
        case run.model.swaps of
            swap :: _ ->
                let
                    latest =
                        run.model.swaps |> List.reverse |> List.head

                    moves =
                        if swap.trick == LastChange && latest == Just swap then
                            [ "g", "." ]

                        else
                            keysTo swap.position run
                in
                fixAll (stepsLeft - 1) (press (fixKeys swap.position moves run) run)

            [] ->
                case Curiouser.wrongPositions run.model of
                    wrong :: _ ->
                        fixAll (stepsLeft - 1) (press (fixKeys wrong (keysTo wrong run) run) run)

                    [] ->
                        fixAll (stepsLeft - 1) (wait 100 run |> readOn)


{-| Once the closing story is up, Enter reads it to the end.
-}
readOn : Run Curiouser.Model -> Run Curiouser.Model
readOn run =
    if run.model.finished then
        press (List.repeat 6 "Enter") run

    else
        run


{-| Wait until the next swap shows.
-}
waitForSwap : Int -> Run Curiouser.Model -> Run Curiouser.Model
waitForSwap stepsLeft run =
    if stepsLeft <= 0 || not (List.isEmpty run.model.swaps) then
        run

    else
        waitForSwap (stepsLeft - 1) (wait 50 run)


{-| Fix swaps with `fixAll`'s keys until the next one is of `trick`.
-}
playUntil : Trick -> Int -> Run Curiouser.Model -> Run Curiouser.Model
playUntil trick stepsLeft run =
    let
        waited =
            waitForSwap 400 run
    in
    case waited.model.swaps of
        swap :: _ ->
            if swap.trick == trick || stepsLeft <= 0 then
                waited

            else
                playUntil trick (stepsLeft - 1) (press (fixKeys swap.position (keysTo swap.position waited) waited) waited)

        [] ->
            waited


suite : Test
suite =
    describe "Chapter 5: the mouse swaps letters"
        [ describe "every difficulty can be finished, for its tarts"
            (List.map
                (\( key, difficulty ) ->
                    test (Difficulty.name context.texts difficulty) <|
                        \_ ->
                            start key
                                |> fixAll 2000
                                |> (\run -> ( Playthrough.finishedWith run, run.model.escaped, run.model.fixed ))
                                |> Expect.equal ( Just (Difficulty.tarts difficulty), 0, Curiouser.total difficulty )
                )
                [ ( "1", Easy ), ( "2", Challenge ), ( "3", Mad ) ]
            )
        , test "the text is the address, in the language of the moment" <|
            \_ -> start "1" |> text |> Expect.equal (context.texts.curiouser.address ++ "\n")
        , test "the first swap is close to the cursor, and r fixes it" <|
            \_ ->
                let
                    run =
                        start "1" |> waitForSwap 400
                in
                case run.model.swaps of
                    [ swap ] ->
                        Expect.all
                            [ \_ -> abs (swap.position - cursor run) |> Expect.atMost 3
                            , \_ -> Curiouser.wrongPositions run.model |> Expect.equal [ swap.position ]
                            , \_ ->
                                press (fixKeys swap.position (keysTo swap.position run) run) run
                                    |> (\fixed -> ( fixed.model.fixed, Curiouser.wrongPositions fixed.model ))
                                    |> Expect.equal ( 1, [] )
                            ]
                            ()

                    _ ->
                        Expect.fail "one swap expected"
        , test "the mouse only swaps letters the player can type, for others of them" <|
            \_ ->
                let
                    seen stepsLeft run found =
                        if stepsLeft <= 0 || Playthrough.finishedWith run /= Nothing then
                            found

                        else
                            case run.model.swaps of
                                swap :: _ ->
                                    seen (stepsLeft - 1)
                                        (press (fixKeys swap.position (keysTo swap.position run) run) run)
                                        (( charAt swap.position run.model.goal, charAt swap.position (text run) ) :: found)

                                [] ->
                                    seen (stepsLeft - 1) (wait 100 run |> readOn) found

                    typable letter =
                        List.member letter (List.map String.fromChar Curiouser.swappable)
                in
                seen 2000 (start "3") []
                    |> List.all (\( wanted, swapped ) -> typable wanted && typable swapped && wanted /= swapped)
                    |> Expect.equal True
        , test "a wrong letter further along the line: f and that letter lands on it" <|
            \_ ->
                let
                    run =
                        start "2" |> playUntil Find 40
                in
                case run.model.swaps of
                    swap :: _ ->
                        press [ "f", charAt swap.position (text run) ] run
                            |> cursor
                            |> Expect.equal swap.position

                    [] ->
                        Expect.fail "no swap"
        , test "f then r without ; changes every selected letter" <|
            \_ ->
                let
                    run =
                        start "2" |> playUntil Find 40
                in
                case run.model.swaps of
                    swap :: _ ->
                        press [ "f", charAt swap.position (text run), "r", charAt swap.position run.model.goal ] run
                            |> (\after -> List.length (Curiouser.wrongPositions after.model))
                            |> Expect.atLeast 2

                    [] ->
                        Expect.fail "no swap"
        , test "a swap is a change to the text, so g. jumps to it" <|
            \_ ->
                let
                    run =
                        start "1" |> playUntil LastChange 40
                in
                case run.model.swaps of
                    swap :: _ ->
                        press [ "g", "g", "g", "." ] run |> cursor |> Expect.equal swap.position

                    [] ->
                        Expect.fail "no swap"
        , test "a wrong letter left alone: the mouse runs off with it, and it stays wrong" <|
            \_ ->
                let
                    run =
                        start "2" |> waitForSwap 400

                    position =
                        List.map .position run.model.swaps

                    later =
                        wait (Curiouser.lifetime Challenge + 100) run
                in
                ( later.model.escaped, List.all (\p -> List.member p (Curiouser.wrongPositions later.model)) position, Playthrough.toastCount later > Playthrough.toastCount run )
                    |> Expect.equal ( 1, True, True )
        , test "if the mouse gets away with every letter, fixing them afterwards still ends the chapter, with one tart" <|
            \_ ->
                start "3"
                    |> wait (toFloat (Curiouser.total Mad) * (Curiouser.lifetime Mad + 1200))
                    |> (\run ->
                            if List.isEmpty run.model.swaps && run.model.spawned == Curiouser.total Mad then
                                fixAll 500 run

                            else
                                run
                       )
                    |> Playthrough.finishedWith
                    |> Expect.equal (Just 1)
        , test "without the letters fixed, the chapter doesn't end" <|
            \_ ->
                start "3"
                    |> wait (toFloat (Curiouser.total Mad) * (Curiouser.lifetime Mad + 1200))
                    |> (\run -> ( run.model.finished, List.isEmpty (Curiouser.wrongPositions run.model) ))
                    |> Expect.equal ( False, False )
        , test "selecting, inserting and gw wait for later chapters" <|
            \_ ->
                let
                    run =
                        start "1"
                in
                [ [ "w" ], [ "x" ], [ "d" ], [ "i" ], [ "e" ], [ "b" ], [ "g", "w" ] ]
                    |> List.map (\keys -> press keys run |> Playthrough.toastCount)
                    |> List.all (\toasts -> toasts > Playthrough.toastCount run)
                    |> Expect.equal True
        , test "r, f, ; and the g jumps are unlocked" <|
            \_ ->
                [ Core.ReplaceWith 'a', Core.FindChar 1 'a', Core.CollapseSelection, Core.GotoLineStart, Core.GotoLineEnd, Core.GotoFileStart, Core.GotoLastLine, Core.GotoLastModification ]
                    |> List.all Curiouser.isUnlocked
                    |> Expect.equal True
        , test "the German address keeps its length when the mouse swaps letters" <|
            \_ ->
                let
                    german =
                        { texts = Texts.forLanguage German, layout = SwissQwertz }

                    run =
                        Playthrough.start (Curiouser.init (Random.initialSeed 4))
                            |> Playthrough.sendAll (Curiouser.update german) (List.map Curiouser.KeyPressed (List.repeat 12 "Enter" ++ [ "1" ]))
                            |> Playthrough.sendAll (Curiouser.update german) (List.repeat 40 (Curiouser.Frame 50))
                in
                ( String.length (text run), List.length (Curiouser.wrongPositions run.model) )
                    |> Expect.equal ( String.length (german.texts.curiouser.address ++ "\n"), 1 )
        ]
