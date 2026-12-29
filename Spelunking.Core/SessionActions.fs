(* Executes intents against sessions, including modal flow, save/load, and turn-taking actions. *)
module Spelunk.SessionActions

open System
open Spelunk.Application
open Spelunk.Domain
open Spelunk.Messages
open Spelunk.Model
open Spelunk.Output
open Spelunk.Services

let private outputEvents previousSession nextSession =
    let openedModal =
        match previousSession.Modal, nextSession.Modal with
        | NoModal, LookMode _
        | NoModal, TargetMode _
        | NoModal, InventoryMode
        | NoModal, TimeShiftPrompt _
        | NoModal, QuitConfirm -> true
        | _ -> false

    let closedModal =
        match previousSession.Modal, nextSession.Modal with
        | LookMode _, NoModal
        | TargetMode _, NoModal
        | InventoryMode, NoModal
        | TimeShiftPrompt _, NoModal
        | QuitConfirm, NoModal -> true
        | _ -> false

    let transitionEvents =
        if nextSession.State.World <> previousSession.State.World then
            [ SpeakText "The Tardis hurtles through time and space and re-materialized." ]
        else
            []

    modalEvents openedModal closedModal @ transitionEvents

let private directionalTarget dx dy state =
    let rec advance point stepsRemaining =
        if stepsRemaining <= 0 then
            point
        else
            let nextPoint =
                { X = point.X + dx
                  Y = point.Y + dy }

            let inBounds =
                nextPoint.X >= 0
                && nextPoint.X < state.Map.Width
                && nextPoint.Y >= 0
                && nextPoint.Y < state.Map.Height

            if not inBounds then
                point
            else
                advance nextPoint (stepsRemaining - 1)

    let range = state.Player.RangedWeapon |> Option.map (fun weapon -> weapon.Range) |> Option.defaultValue 0
    advance state.Player.Position range

let private monsterAt point state =
    state.Monsters |> List.tryFind (fun monster -> monster.Position = point)

let private isInterestingTile point state =
    match monsterAt point state with
    | Some _ -> true
    | None ->
        match state.Map.Tiles[point.Y, point.X] with
        | Floor -> false
        | Wall
        | Tardis -> true

let private firstVisibleInterestingTileInDirection dx dy state =
    let origin = state.Player.Position

    let rec walk point =
        let nextPoint =
            { X = point.X + dx
              Y = point.Y + dy }

        let inBounds =
            nextPoint.X >= 0
            && nextPoint.X < state.Map.Width
            && nextPoint.Y >= 0
            && nextPoint.Y < state.Map.Height

        if not inBounds then
            None
        elif not state.VisibleTiles[nextPoint.Y, nextPoint.X] then
            None
        elif isInterestingTile nextPoint state then
            Some nextPoint
        else
            walk nextPoint

    walk origin

let private nextVisibleInterestingTileBeyondCursor cursor state =
    let origin = state.Player.Position
    let dx = compare (cursor.X - origin.X) 0
    let dy = compare (cursor.Y - origin.Y) 0

    if dx = 0 && dy = 0 then
        None
    else
        let rec walk point =
            let nextPoint =
                { X = point.X + dx
                  Y = point.Y + dy }

            let inBounds =
                nextPoint.X >= 0
                && nextPoint.X < state.Map.Width
                && nextPoint.Y >= 0
                && nextPoint.Y < state.Map.Height

            if not inBounds then
                None
            elif not state.VisibleTiles[nextPoint.Y, nextPoint.X] then
                None
            elif isInterestingTile nextPoint state then
                Some nextPoint
            else
                walk nextPoint

        walk cursor

let private applyAction command (session: Session) =
    let result = updateDetailed command session.State
    let withHistory =
        if result.State.TurnCount <> session.State.TurnCount || result.State.World <> session.State.World then
            SessionHistory.recordAction command session
        else
            session

    let events =
        [ yield! result.Sounds |> List.map PlaySound
          yield! result.ProjectilePaths |> List.map AnimateProjectile ]

    { withHistory with State = result.State }, events

let private neighborDirections =
    [ (-1, -1); (0, -1); (1, -1)
      (-1, 0);           (1, 0)
      (-1, 1);  (0, 1);  (1, 1) ]

let private isOpenGround state point =
    point.X >= 0
    && point.X < state.Map.Width
    && point.Y >= 0
    && point.Y < state.Map.Height
    && Simulation.isWalkable (Simulation.tileAt state.Map point)

let private canStepTo state point =
    isOpenGround state point
    && not (state.Monsters |> List.exists (fun monster -> monster.Position = point))

let private followRunDirection state previousPosition currentPosition =
    let neighbor dx dy =
        { X = currentPosition.X + dx
          Y = currentPosition.Y + dy }

    // A diagonal tile beside an open straight step belongs to that same passage, so a bend is not a branch.
    let isSeparateExit dx dy =
        dx = 0
        || dy = 0
        || not (isOpenGround state (neighbor dx 0) || isOpenGround state (neighbor 0 dy))

    neighborDirections
    |> List.filter (fun (dx, dy) ->
        let candidate = neighbor dx dy
        candidate <> previousPosition && isOpenGround state candidate && isSeparateExit dx dy)
    |> function
        | [ nextDirection ] -> Some nextDirection
        | _ -> None

let private visibleMonsterIds state =
    state.Monsters
    |> List.filter (fun monster -> state.VisibleTiles[monster.Position.Y, monster.Position.X])
    |> List.map (fun monster -> monster.Id)
    |> Set.ofList

let private newlyVisibleMonsterSeen previousState nextState =
    let previouslyVisible = visibleMonsterIds previousState

    nextState
    |> visibleMonsterIds
    |> Set.exists (fun monsterId -> not (Set.contains monsterId previouslyVisible))

/// True when a held movement key should stop moving the player until it is pressed again.
let interruptsHeldMovement (previousSession: Session) (nextSession: Session) events =
    previousSession.Modal <> NoModal
    || nextSession.State.World <> previousSession.State.World
    || List.contains (PlaySound PlayerHurt) events
    || newlyVisibleMonsterSeen previousSession.State nextSession.State

let private applyRun dx dy (session: Session) =
    let rec moveLoop (currentSession: Session) visited events currentDx currentDy =
        let position = currentSession.State.Player.Position
        let nextPosition = { X = position.X + currentDx; Y = position.Y + currentDy }

        if currentSession.State.Player.Hp <= 0
           || Set.contains nextPosition visited
           || not (canStepTo currentSession.State nextPosition) then
            currentSession, List.rev events
        else
            let nextSession, stepEvents = applyAction (Move(currentDx, currentDy)) currentSession
            let nextState = nextSession.State
            let nextEvents = List.rev stepEvents @ events

            if nextState.World <> currentSession.State.World then
                // Projectile coordinates belong to the world the player just left.
                let carriedEvents =
                    nextEvents |> List.rev |> List.filter (function AnimateProjectile _ -> false | _ -> true)

                nextSession, carriedEvents
            elif newlyVisibleMonsterSeen currentSession.State nextState then
                nextSession, List.rev nextEvents
            else
                match followRunDirection nextState position nextState.Player.Position with
                | Some (nextDx, nextDy) ->
                    moveLoop nextSession (Set.add nextPosition visited) nextEvents nextDx nextDy
                | None -> nextSession, List.rev nextEvents

    moveLoop session (Set.singleton session.State.Player.Position) [] dx dy

let private saveCurrentSession services (session: Session) =
    try
        services.SaveGame(session.State, session.History)

        { session with
            State = addMessage "Game saved." session.State
            Modal = NoModal }
    with ex ->
        { session with
            State = addMessage $"Save failed: {ex.Message}" session.State
            Modal = NoModal }

let private loadSavedSession services (session: Session) =
    try
        match services.TryLoadGame () with
        | Some (loadedState, loadedHistory) ->
            { State = addMessage "Game loaded." loadedState
              Modal = NoModal
              History = loadedHistory }
        | None ->
            { session with
                State = addMessage "No saved game found." session.State
                Modal = NoModal }
    with ex ->
        { session with
            State = addMessage $"Load failed: {ex.Message}" session.State
            Modal = NoModal }

let applyIntent services intent (session: Session) : Transition =
    let gameOver = session.State.Player.Hp <= 0

    match intent with
    | Quit when gameOver -> { NextSession = None; Events = [] }
    | Ignore -> { NextSession = Some session; Events = [] }
    | _ when gameOver && intent <> LoadGame -> { NextSession = Some session; Events = [] }
    | _ ->
        let nextSession, actionEvents =
            match session.Modal, intent with
            | NoModal, Quit ->
                { session with Modal = QuitConfirm }, []
            | QuitConfirm, Confirm ->
                session, []
            | QuitConfirm, Cancel
            | QuitConfirm, Quit ->
                { session with Modal = NoModal }, []
            | NoModal, Act command ->
                applyAction command session
            | NoModal, Run (dx, dy) ->
                applyRun dx dy session
            | NoModal, UseTimeShifter ->
                { session with Modal = TimeShiftPrompt "" }, []
            | NoModal, SaveGame ->
                saveCurrentSession services session, []
            | modal, LoadGame when modal = NoModal || gameOver ->
                loadSavedSession services session, []
            | NoModal, OpenLook ->
                { session with Modal = LookMode session.State.Player.Position }, []
            | NoModal, OpenTarget ->
                { session with Modal = TargetMode session.State.Player.Position }, []
            | NoModal, OpenInventory ->
                { session with Modal = InventoryMode }, []
            | LookMode cursor, MoveCursor (dx, dy) ->
                let nextSession =
                    match firstVisibleInterestingTileInDirection dx dy session.State with
                    | Some nextCursor ->
                        { session with Modal = LookMode nextCursor }
                    | None ->
                        { session with
                            State = addMessage "You can see nothing there." session.State
                            Modal = LookMode cursor }

                nextSession, []
            | LookMode cursor, Confirm ->
                match nextVisibleInterestingTileBeyondCursor cursor session.State with
                | Some nextCursor ->
                    { session with Modal = LookMode nextCursor }, []
                | None ->
                    { session with Modal = NoModal }, []
            | LookMode _, Cancel ->
                { session with Modal = NoModal }, []
            | TargetMode _, MoveCursor (dx, dy) when dx <> 0 || dy <> 0 ->
                let target = directionalTarget dx dy session.State
                let updatedSession, events = applyAction (FireAt target) session
                { updatedSession with Modal = NoModal }, events
            | TargetMode cursor, Confirm ->
                let updatedSession, events = applyAction (FireAt cursor) session
                { updatedSession with Modal = NoModal }, events
            | TargetMode _, Cancel ->
                { session with Modal = NoModal }, []
            | InventoryMode, Confirm
            | InventoryMode, Cancel ->
                { session with Modal = NoModal }, []
            | TimeShiftPrompt turnsText, EnterDigit digit ->
                if turnsText.Length >= 2 then
                    session, []
                else
                    { session with Modal = TimeShiftPrompt(turnsText + string digit) }, []
            | TimeShiftPrompt turnsText, EraseDigit ->
                let nextText =
                    if String.IsNullOrEmpty turnsText then
                        ""
                    else
                        turnsText.Substring(0, turnsText.Length - 1)

                { session with Modal = TimeShiftPrompt nextText }, []
            | TimeShiftPrompt turnsText, Confirm ->
                match Int32.TryParse turnsText with
                | true, turns when turns >= 1 && turns <= 10 ->
                    SessionHistory.rewindSession turns session, []
                | _ ->
                    { session with
                        State = addMessage "Enter a turn count from 1 to 10." session.State
                        Modal = NoModal },
                    []
            | TimeShiftPrompt _, Cancel ->
                { session with Modal = NoModal }, []
            | _, _ ->
                session, []

        let nextSessionOption =
            match session.Modal, intent with
            | QuitConfirm, Confirm -> None
            | _ -> Some nextSession

        { NextSession = nextSessionOption
          Events =
            match nextSessionOption with
            | Some resolved ->
                outputEvents session resolved @ actionEvents
            | None -> [] }
