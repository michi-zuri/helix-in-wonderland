module EditorFindReplaceTest exposing (suite)

{-| Helix's `f` (find a character) and `r` (replace every selected
character), played through `Editor.Session` like a player would. The
behaviour follows Helix's `find_char` and `replace` in
`helix-term/src/commands.rs`.
-}

import Editor.Core as Core exposing (Command(..))
import Editor.Session as Session exposing (Session)
import Expect
import Test exposing (Test, describe, test)


press : List String -> Session -> Session
press keys session =
    List.foldl (\key current -> outcomeSession (Session.press (always True) key current)) session keys


outcomeSession : Session.Outcome -> Session
outcomeSession outcome =
    case outcome of
        Session.Ran ran ->
            ran.session

        Session.Waiting next ->
            next

        Session.Locked next ->
            next

        Session.Ignored next ->
            next


cursor : Session -> ( Int, Int )
cursor session =
    Core.cursorLineColumn (Session.buffer session)


selected : Session -> String
selected session =
    Core.selectedText (Session.buffer session)


text : Session -> String
text session =
    Core.toString (Session.buffer session)


cake : Session
cake =
    Session.start "eat me and grow\nall the crumbs\n"


suite : Test
suite =
    describe "f and r"
        [ test "f then a letter selects from the cursor up to that letter" <|
            \_ -> press [ "f", "m" ] cake |> selected |> Expect.equal "eat m"
        , test "the cursor lands on the letter" <|
            \_ -> press [ "f", "g" ] cake |> cursor |> Expect.equal ( 1, 12 )
        , test "f skips the letter under the cursor and finds the next one" <|
            \_ -> press [ "f", "e" ] cake |> cursor |> Expect.equal ( 1, 6 )
        , test "f again goes on to the next one, selecting from the last" <|
            \_ -> press [ "f", "a", "f", "a" ] cake |> selected |> Expect.equal "at me a"
        , test "a count finds that many, selecting from where the cursor was" <|
            \_ -> press [ "2", "f", "a" ] cake |> selected |> Expect.equal "eat me a"
        , test "f looks past the end of the line, as Helix does" <|
            \_ -> press [ "f", "c" ] cake |> cursor |> Expect.equal ( 2, 9 )
        , test "a letter that isn't there changes nothing" <|
            \_ -> press [ "l", "f", "z" ] cake |> Expect.all [ cursor >> Expect.equal ( 1, 2 ), selected >> Expect.equal "a" ]
        , test "Esc after f cancels it; the next key is a command again" <|
            \_ -> press [ "f", "Escape", "l" ] cake |> cursor |> Expect.equal ( 1, 2 )
        , test "f waits for its letter" <|
            \_ -> press [ "f" ] cake |> Session.isWaiting |> Expect.equal True
        , test "r then a letter replaces the character under the cursor" <|
            \_ -> press [ "r", "s" ] cake |> text |> Expect.equal "sat me and grow\nall the crumbs\n"
        , test "r keeps the cursor where it was" <|
            \_ -> press [ "l", "r", "s" ] cake |> cursor |> Expect.equal ( 1, 2 )
        , test "r replaces every selected character" <|
            \_ -> press [ "f", "t", "r", "k" ] cake |> text |> Expect.equal "kkk me and grow\nall the crumbs\n"
        , test "; then r replaces only the found letter" <|
            \_ -> press [ "f", "t", ";", "r", "k" ] cake |> text |> Expect.equal "eak me and grow\nall the crumbs\n"
        , test "r leaves line breaks alone" <|
            \_ -> press [ "f", "c", "r", "x" ] cake |> text |> Expect.equal "xxxxxxxxxxxxxxx\nxxxxxxxxxrumbs\n"
        , test "u undoes a replace" <|
            \_ -> press [ "r", "s", "u" ] cake |> text |> Expect.equal "eat me and grow\nall the crumbs\n"
        , test "g. goes back to the last replace" <|
            \_ -> press [ "4", "l", "r", "n", "g", "g", "g", "." ] cake |> cursor |> Expect.equal ( 1, 5 )
        , test "Esc after r cancels it" <|
            \_ -> press [ "r", "Escape" ] cake |> text |> Expect.equal "eat me and grow\nall the crumbs\n"
        , test "a chapter that hasn't unlocked f gets Locked, and the next key is a command" <|
            \_ ->
                let
                    onlyMoving command =
                        List.member command [ MoveLeft, MoveRight ]

                    afterF =
                        Session.press onlyMoving "f" cake
                in
                case afterF of
                    Session.Locked next ->
                        Session.press onlyMoving "l" next |> outcomeSession |> cursor |> Expect.equal ( 1, 2 )

                    _ ->
                        Expect.fail "f should be locked"
        , test "a locked r is reported too" <|
            \_ ->
                case Session.press (always False) "r" cake of
                    Session.Locked _ ->
                        Expect.pass

                    _ ->
                        Expect.fail "r should be locked"
        ]
