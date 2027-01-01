module Editor.Session exposing
    ( Session, start, fromBuffer, buffer, keystrokes, recentKeys, pendingCount, isWaiting, jumpLabels
    , Outcome(..), press, isAfterJ, escapeConfig, splash, replaceChar, apply, withBuffer, matches, matchesExactly, exactLines, matchingLines
    )

{-| One player working on one text: the buffer plus what the status line
and the score need (keystrokes, the last few keys).

Chapters decide which commands are unlocked by passing a predicate to
`press`. A locked command is reported, not run, so the chapter can explain
that it comes later.

In Normal mode, digits before a command are a count, as in Helix: `3x`
selects three lines, `5w` the fifth word ahead (see `Core.applyTimes`). A
count can't start with 0, and Esc or any key that isn't a command drops it.

`g` starts a two-key command (Helix's goto mode): `gh` goes to the start of
the line, `gl` to its end, and so on (see `Keymap.gotoCommand`). Any other
key after `g` cancels it.

`gw` puts a two-letter label on every word (`jumpLabels`); typing a label
selects that word, as in Helix. Esc or a key that matches no label cancels.

`.` repeats the last change, as in Helix (#74): a `c`, `i` or `a` with
everything typed until Insert mode ended, or a `d`.

@docs Session, start, fromBuffer, buffer, keystrokes, recentKeys, pendingCount, isWaiting, jumpLabels
@docs Outcome, press, isAfterJ, escapeConfig, splash, replaceChar, apply, withBuffer, matches, matchesExactly, exactLines, matchingLines

-}

import Editor.Core as Core exposing (Buffer, Command(..), Mode(..))
import Editor.Keymap as Keymap


type Session
    = Session
        { buffer : Buffer
        , keystrokes : Int
        , recentKeys : List String
        , count : String
        , afterG : Bool
        , charPrompt : Maybe CharPrompt
        , jump : Maybe Jump
        , afterJ : Bool
        , recording : Maybe (List Command)
        , lastChange : Maybe (List Command)
        }


{-| `f` (with its count) or `r` waiting for the character it works with.
-}
type CharPrompt
    = FindPrompt Int
    | ReplacePrompt


{-| `gw` in progress: the labels, and the first letter once it is typed.
-}
type alias Jump =
    { labels : List ( String, { anchor : Int, head : Int } )
    , typed : String
    }


start : String -> Session
start text =
    fromBuffer (Core.fromString text)


{-| Start from a buffer set up already, for example with soft wrap.
-}
fromBuffer : Buffer -> Session
fromBuffer startingBuffer =
    Session { buffer = startingBuffer, keystrokes = 0, recentKeys = [], count = "", afterG = False, charPrompt = Nothing, jump = Nothing, afterJ = False, recording = Nothing, lastChange = Nothing }


{-| The labels `gw` shows, at the start of each word they belong to. Once
the first letter is typed, only the labels starting with it remain.
-}
jumpLabels : Session -> List { position : Int, label : String }
jumpLabels (Session s) =
    case s.jump of
        Just jump ->
            jump.labels
                |> List.filter (\( label, _ ) -> String.startsWith jump.typed label)
                |> List.map (\( label, range ) -> { position = range.anchor, label = label })

        Nothing ->
            []


labelLetters : List Char
labelLetters =
    String.toList "abcdefghijklmnopqrstuvwxyz"


{-| "aa", "ab", ... one label per word, as many as two letters allow.
-}
labelsFor : Buffer -> List ( String, { anchor : Int, head : Int } )
labelsFor current =
    let
        names =
            labelLetters |> List.concatMap (\first -> List.map (\second -> String.fromList [ first, second ]) labelLetters)
    in
    List.map2 Tuple.pair names (Core.wordStarts current)


buffer : Session -> Buffer
buffer (Session s) =
    s.buffer


{-| Put an earlier buffer back, keeping the keystrokes counted so far:
chapter 3's key slipping out on mad throws away what was typed (#109).
-}
withBuffer : Buffer -> Session -> Session
withBuffer earlier (Session s) =
    Session { s | buffer = earlier, count = "", afterG = False, charPrompt = Nothing, jump = Nothing, afterJ = False, recording = Nothing }


keystrokes : Session -> Int
keystrokes (Session s) =
    s.keystrokes


{-| The last Normal-mode keys, oldest first, as Helix shows them in its
status line.
-}
recentKeys : Session -> List String
recentKeys (Session s) =
    List.reverse s.recentKeys


{-| The count typed so far, `""` when there is none: Helix shows it in the
status line.
-}
pendingCount : Session -> String
pendingCount (Session s) =
    s.count


{-| Is a count, a `g`, a `gw`, an `f` or an `r` waiting for the rest of its
command?
-}
isWaiting : Session -> Bool
isWaiting (Session s) =
    s.count /= "" || s.afterG || s.jump /= Nothing || s.charPrompt /= Nothing


{-| `Waiting` is a key that starts a command without finishing it: a digit
of a count, or `g`. The command after a count runs with that count (`count`
is 1 without one).
-}
type Outcome
    = Ran { command : Command, count : Int, before : Buffer, session : Session }
    | Waiting Session
    | Locked Session
    | Ignored Session


{-| A key from the player. In Insert mode, `j` starts a key sequence, as
this Helix `config.toml` sets up (#110):

    [keys.insert.j]
    k = "normal_mode"
    j = [":insert-output printf j", "move_char_right"]

`j` alone waits, with no timeout (`isAfterJ`; the chapter shows a little
menu): `k` then leaves Insert mode, `j` types one j, and any other key types
the j and then itself, as Helix does with a sequence it doesn't know.

-}
press : (Command -> Bool) -> String -> Session -> Outcome
press isUnlocked key ((Session s) as session) =
    if s.afterJ then
        let
            settled =
                Session { s | afterJ = False }
        in
        if key == "k" then
            Ran
                { command = ExitInsert
                , count = 1
                , before = s.buffer
                , session =
                    Session
                        { s
                            | afterJ = False
                            , buffer = Core.apply ExitInsert s.buffer
                            , keystrokes = s.keystrokes + 1
                            , recording = Nothing
                            , lastChange = finishRecording s
                        }
                }

        else if key == "j" then
            pressNormally isUnlocked "j" settled

        else
            pressNormally isUnlocked
                key
                (Session
                    { s
                        | afterJ = False
                        , buffer = Core.apply (TypeChar 'j') s.buffer
                        , recording = Maybe.map ((::) (TypeChar 'j')) s.recording
                    }
                )

    else if Core.mode s.buffer == Insert && key == "j" && isUnlocked (TypeChar 'j') then
        Waiting (Session { s | afterJ = True, keystrokes = s.keystrokes + 1 })

    else
        case s.jump of
            Just jump ->
                pickLabel key jump (Session { s | jump = Nothing })

            Nothing ->
                pressNormally isUnlocked key session


{-| The Helix `config.toml` the game behaves like, shown when fullscreen
starts (#110).
-}
escapeConfig : String
escapeConfig =
    String.join "\n"
        [ "[keys.insert.j]"
        , "k = \"normal_mode\""
        , "j = [\":insert-output printf j\", \"move_char_right\"]"
        , ""
        , "[keys.select.j]"
        , "k = \"normal_mode\""
        , "j = [\":insert-output printf j\", \"move_char_right\"]"
        ]


{-| Is a `j` in Insert mode waiting for the key after it (`k` for Normal
mode, `j` for a j)? The chapter shows the little menu Helix shows then.
-}
isAfterJ : Session -> Bool
isAfterJ (Session s) =
    s.afterJ


pressNormally : (Command -> Bool) -> String -> Session -> Outcome
pressNormally isUnlocked key (Session s) =
    case ( Core.mode s.buffer, s.charPrompt ) of
        ( Normal, Just prompt ) ->
            -- The character after `f` or `r`; Esc or a key that types no
            -- single character cancels, as in Helix.
            let
                settled =
                    Session { s | charPrompt = Nothing, count = "" }
            in
            case ( String.toList key, prompt ) of
                ( [ char ], FindPrompt count ) ->
                    run isUnlocked key settled (Just (FindChar count char))

                ( [ char ], ReplacePrompt ) ->
                    run isUnlocked key settled (Just (ReplaceWith char))

                _ ->
                    Ignored settled

        _ ->
            pressCommandKey isUnlocked key (Session { s | charPrompt = Nothing })


pressCommandKey : (Command -> Bool) -> String -> Session -> Outcome
pressCommandKey isUnlocked key (Session s) =
    let
        mode =
            Core.mode s.buffer

        waitFor next =
            Waiting
                (Session
                    { next
                        | keystrokes = s.keystrokes + 1
                        , recentKeys = remember mode key s.recentKeys
                    }
                )
    in
    if mode == Normal && s.afterG && Keymap.gotoCommand key == Just GotoWord then
        if isUnlocked GotoWord then
            waitFor { s | afterG = False, count = "", jump = Just { labels = labelsFor s.buffer, typed = "" } }

        else
            Locked (Session { s | afterG = False, count = "" })

    else if mode == Normal && s.afterG then
        -- The second key of a goto command. A count only matters for `gg`:
        -- `5gg` goes to line 5, as in Helix; the others ignore it.
        let
            command =
                case ( Keymap.gotoCommand key, String.toInt s.count ) of
                    ( Just GotoFileStart, Just number ) ->
                        Just (GotoLineNumber number)

                    ( other, _ ) ->
                        other
        in
        run isUnlocked key (Session { s | afterG = False, count = "" }) command

    else if mode == Normal && key == "g" then
        waitFor { s | afterG = True }

    else if mode == Normal && key == "f" then
        let
            count =
                String.toInt s.count |> Maybe.withDefault 1
        in
        if isUnlocked (FindChar count 'f') then
            waitFor { s | charPrompt = Just (FindPrompt count), count = "" }

        else
            Locked (Session { s | count = "" })

    else if mode == Normal && key == "r" then
        if isUnlocked (ReplaceWith 'r') then
            waitFor { s | charPrompt = Just ReplacePrompt, count = "" }

        else
            Locked (Session { s | count = "" })

    else if mode == Normal && isCountDigit key s.count then
        waitFor { s | count = s.count ++ key }

    else
        run isUnlocked key (Session s) (Keymap.commandFor mode key)


{-| A letter typed while `gw` shows its labels. The first narrows them
down, the second picks a word; anything else cancels.
-}
pickLabel : String -> Jump -> Session -> Outcome
pickLabel key jump (Session s) =
    let
        typed =
            jump.typed ++ key

        matching =
            List.filter (\( label, _ ) -> String.startsWith typed label) jump.labels
    in
    case ( String.length typed, matching ) of
        ( 1, _ :: _ ) ->
            Waiting
                (Session
                    { s
                        | jump = Just { jump | typed = typed }
                        , keystrokes = s.keystrokes + 1
                        , recentKeys = remember Normal key s.recentKeys
                    }
                )

        ( 2, [ ( _, range ) ] ) ->
            run (always True) key (Session s) (Just (SelectRange range))

        _ ->
            Ignored (Session s)


{-| Run `maybeCommand` (the command `key` finished), if it is unlocked.
-}
run : (Command -> Bool) -> String -> Session -> Maybe Command -> Outcome
run isUnlocked key (Session s) maybeCommand =
    let
        mode =
            Core.mode s.buffer

        withoutCount =
            Session { s | count = "", afterG = False, charPrompt = Nothing, jump = Nothing }
    in
    case maybeCommand of
        Just command ->
            if isUnlocked command then
                let
                    count =
                        String.toInt s.count |> Maybe.withDefault 1
                in
                Ran
                    { command = command
                    , count = count
                    , before = s.buffer
                    , session =
                        Session
                            { s
                                | buffer =
                                    if command == RepeatLastChange then
                                        repeatChange s.lastChange s.buffer

                                    else
                                        Core.applyTimes count command s.buffer
                                , keystrokes = s.keystrokes + 1
                                , recentKeys = remember mode key s.recentKeys
                                , count = ""
                                , afterG = False
                                , jump = Nothing
                                , afterJ = False
                            }
                            |> record mode command
                    }

            else
                Locked withoutCount

        Nothing ->
            Ignored withoutCount


{-| Remember the change being made, for `.` (Helix's repeat): a `c`, `i`
or `a` with everything typed until Insert mode ends, or a `d`. While Insert
mode lasts, `recording` holds it, newest command first.
-}
record : Mode -> Command -> Session -> Session
record mode command (Session s) =
    case ( mode, command ) of
        ( Normal, Delete ) ->
            Session { s | lastChange = Just [ Delete ] }

        ( Normal, _ ) ->
            if List.member command [ Change, InsertBefore, InsertAfter ] then
                Session { s | recording = Just [ command ] }

            else
                Session s

        ( Insert, ExitInsert ) ->
            Session { s | recording = Nothing, lastChange = finishRecording s }

        ( Insert, _ ) ->
            Session { s | recording = Maybe.map ((::) command) s.recording }


finishRecording : { a | recording : Maybe (List Command), lastChange : Maybe (List Command) } -> Maybe (List Command)
finishRecording s =
    case s.recording of
        Just commands ->
            Just (List.reverse commands)

        Nothing ->
            s.lastChange


{-| `.` does the last change again, where the cursor is now: `e .` changes
the next word into the word typed last. It ends back in Normal mode.
-}
repeatChange : Maybe (List Command) -> Buffer -> Buffer
repeatChange change current =
    case change of
        Just commands ->
            let
                changed =
                    List.foldl Core.apply current commands
            in
            if Core.mode changed == Insert then
                Core.apply ExitInsert changed

            else
                changed

        Nothing ->
            current


{-| A word put in from outside, not typed (see `Core.splash`).
-}
splash : { line : Int, word : Int, text : String } -> Session -> Session
splash where_ (Session s) =
    Session { s | buffer = Core.splash where_ s.buffer }


{-| One character changed from outside, as a game does (see
`Core.replaceChar`); `g.` goes back there.
-}
replaceChar : Int -> Char -> Session -> Session
replaceChar position char (Session s) =
    Session { s | buffer = Core.replaceChar position char s.buffer }


{-| A count starts with 1-9; after that 0 is fine too.
-}
isCountDigit : String -> String -> Bool
isCountDigit key count =
    case String.toList key of
        [ char ] ->
            Char.isDigit char && (char /= '0' || count /= "")

        _ ->
            False


remember : Mode -> String -> List String -> List String
remember mode key recent =
    case mode of
        Normal ->
            List.take 5
                ((if key == "Escape" then
                    "esc"

                  else
                    key
                 )
                    :: recent
                )

        Insert ->
            recent


{-| Does the text read like the target? Extra spaces, spaces at the ends of
lines and empty lines don't count, so a child who deletes a word with `e`
(leaving two spaces) has still done it right.
-}
matches : String -> Session -> Bool
matches target session =
    normalize (Core.toString (buffer session)) == normalize target


{-| Does the text read exactly like the target: the same lines, the same
spaces, nothing extra (#101)? Only the final newline every buffer ends with
doesn't count.
-}
matchesExactly : String -> Session -> Bool
matchesExactly target session =
    exactLines (Core.toString (buffer session)) == exactLines target


{-| The lines of a text as they are, spaces included; a final newline adds
no empty line.
-}
exactLines : String -> List String
exactLines text =
    if String.endsWith "\n" text then
        String.lines (String.dropRight 1 text)

    else
        String.lines text


{-| Something from outside runs a command, not the player: it isn't a
keystroke and doesn't show among the recent keys. Chapter 3's key slipping
out of the lock is `apply ExitInsert`.
-}
apply : Command -> Session -> Session
apply command (Session s) =
    Session { s | buffer = Core.apply command s.buffer, count = "", afterG = False, jump = Nothing, recording = Nothing }


{-| How many lines of the target already read right, line by line.
-}
matchingLines : String -> Session -> Int
matchingLines target session =
    List.map2 (==) (normalize target) (normalize (Core.toString (buffer session)))
        |> List.filter identity
        |> List.length


normalize : String -> List String
normalize text =
    String.lines text
        |> List.map (String.words >> String.join " ")
        |> List.filter (not << String.isEmpty)
