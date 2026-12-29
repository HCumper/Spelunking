(* Browser keyboard mapping for the Bolero host. *)
module Spelunking.Web.Input

open Spelunk.Application
open Spelunk.Model

let private numpadIntent modal digit =
    match modal, digit with
    | TimeShiftPrompt _, _ -> EnterDigit digit
    | _, 0 -> Ignore
    | _, 5 -> Act Wait
    // Numpad digits run left to right from 1 at the bottom, matching their directions on the map.
    | _ -> MoveCursor((digit - 1) % 3 - 1, 1 - (digit - 1) / 3)

let intentFromKey modal (key: string) =
    match key.ToLowerInvariant() with
    | numpad when numpad.Length = 7 && numpad.StartsWith("numpad") && numpad[6] >= '0' && numpad[6] <= '9' ->
        numpadIntent modal (int numpad[6] - int '0')
    | "f5" -> SaveGame
    | "f9" -> LoadGame
    | "q" -> Quit
    | "escape" -> Cancel
    | "enter" -> Confirm
    | "l" -> OpenLook
    | "f" -> OpenTarget
    | "i" -> OpenInventory
    | "t" -> UseTimeShifter
    | " "
    | "clear" -> Act Wait
    | "arrowup"
    | "up"
    | "w" -> MoveCursor(0, -1)
    | "arrowdown"
    | "down"
    | "s" -> MoveCursor(0, 1)
    | "arrowleft"
    | "left"
    | "a" -> MoveCursor(-1, 0)
    | "arrowright"
    | "right"
    | "d" -> MoveCursor(1, 0)
    | "home" -> MoveCursor(-1, -1)
    | "pageup" -> MoveCursor(1, -1)
    | "end" -> MoveCursor(-1, 1)
    | "pagedown" -> MoveCursor(1, 1)
    | digit when digit.Length = 1 && digit[0] >= '0' && digit[0] <= '9' ->
        EnterDigit(int digit[0] - int '0')
    | "backspace" -> EraseDigit
    | _ -> Ignore
