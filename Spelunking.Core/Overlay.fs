(* Builds transient overlay view models for look mode, target mode, inventory, and quit confirmation. *)
module Spelunk.Overlay

open Spelunk.Model
open Spelunk.Application
open Spelunk.SessionHistory

type OverlayColor =
    | Default
    | Inverted
    | Highlight

type OverlayCursorStyle =
    | InspectCursor
    | TargetCursor

type OverlayPanelStyle =
    | FullWidthFooter
    | CenterDialog

type OverlayCursor =
    { Position: Position
      Style: OverlayCursorStyle
      Foreground: OverlayColor
      Background: OverlayColor }

type OverlayPanel =
    { Style: OverlayPanelStyle
      Title: string
      Lines: string list }

type OverlayViewModel =
    { Cursor: OverlayCursor option
      Panel: OverlayPanel option }

let private glyphLabel glyph =
    if glyph >= 32 && glyph <= 126 then
        string (char glyph)
    else
        sprintf "glyph %d" glyph

let private monsterAt point state =
    state.Monsters |> List.tryFind (fun monster -> monster.Position = point)

let private describePoint point state =
    if point = state.Player.Position then
        "You. The scavenger."
    else
        match monsterAt point state with
        | Some monster -> sprintf "%s (%s), HP %d/%d." monster.Name (glyphLabel monster.Glyph) monster.Hp monster.MaxHp
        | None ->
            match state.Map.Tiles[point.Y, point.X] with
            | Wall -> "Rough cavern wall."
            | Floor -> "Open floor."
            | Tardis -> "The TARDIS. Entering it will carry you onward."

let private inventoryLines (player: Actor) =
    let ranged =
        match player.RangedWeapon with
        | None -> "Ranged: none"
        | Some weapon ->
            let ammo = weapon.Ammo |> Option.map string |> Option.defaultValue "unlimited"
            sprintf "Ranged: %s (damage %d, range %d, ammo %s)" weapon.Name weapon.Damage weapon.Range ammo

    [ sprintf "Melee: %s (damage %d)" player.MeleeWeapon.Name player.MeleeWeapon.Damage
      ranged
      ""
      "Esc closes." ]

let overlayViewModel session =
    let width = session.State.Map.Width
    let mapHeight = session.State.Map.Height

    match session.Modal with
    | NoModal -> None
    | LookMode cursor ->
        Some
            { Cursor =
                Some
                    { Position = cursor
                      Style = InspectCursor
                      Foreground = Inverted
                      Background = Highlight }
              Panel =
                Some
                    { Style = FullWidthFooter
                      Title = "LOOK MODE"
                      Lines =
                        [ describePoint cursor session.State
                          "Choose a direction. Enter looks farther along that line. Esc closes." ] } }
    | TargetMode cursor ->
        let player = session.State.Player
        let targetText =
            match player.RangedWeapon with
            | None -> "You have no ranged weapon."
            | Some weapon when cursor = player.Position -> sprintf "%s ready." weapon.Name
            | Some weapon ->
                match monsterAt cursor session.State with
                | Some monster when Spelunk.Simulation.isInWeaponRange player.Position cursor weapon ->
                    sprintf "%s ready: %s at (%d,%d)." weapon.Name monster.Name cursor.X cursor.Y
                | Some monster -> sprintf "%s is out of range for %s." monster.Name weapon.Name
                | None -> sprintf "Aim %s at (%d,%d)." weapon.Name cursor.X cursor.Y

        Some
            { Cursor =
                Some
                    { Position = cursor
                      Style = TargetCursor
                      Foreground = Inverted
                      Background = Highlight }
              Panel =
                Some
                    { Style = FullWidthFooter
                      Title = "TARGET MODE"
                      Lines =
                        [ targetText
                          "Choose a direction to fire. Esc closes." ] } }
    | InventoryMode ->
        Some
            { Cursor = None
              Panel =
                Some
                    { Style = CenterDialog
                      Title = "INVENTORY"
                      Lines = inventoryLines session.State.Player } }
    | TimeShiftPrompt turnsText ->
        Some
            { Cursor = None
              Panel =
                Some
                    { Style = CenterDialog
                      Title = "TIME SHIFTER"
                      Lines =
                        [ sprintf "Turns to rewind (1-10): %s" (if turnsText = "" then "_" else turnsText)
                          sprintf "Available: %d" (min 10 (availableRewindTurns session))
                          "Type digits, Enter confirms, Esc closes." ] } }
    | QuitConfirm ->
        Some
            { Cursor = None
              Panel =
                Some
                    { Style = CenterDialog
                      Title = "QUIT?"
                      Lines =
                        [ "Press Enter to quit."
                          "Press Esc to stay." ] } }
