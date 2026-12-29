(* Elmish model and update loop for the static Bolero host. *)
module Spelunking.Web.App

open Elmish
open Spelunk.Application
open Spelunk.Model
open Spelunk.Output
open Spelunk.Services
open Spelunk.SessionActions

type Model =
    { Session: Session
      Camera: Position
      ViewportColumns: int
      ViewportRows: int
      Effects: OutputEvent list
      EffectId: int }

type Message =
    | KeyDown of string
    | NewGame
    | ResizeViewport of columns: int * rows: int
    | ClearEffects of effectId: int

let private services : Services =
    { SaveGame = fun (state, history) -> Spelunking.Web.Storage.saveGame (state, history)
      TryLoadGame = Spelunking.Web.Storage.tryLoadGame
      Speak = Spelunking.Web.Speech.speak }

let private maxColumns = 72
let private maxRows = 30
let private cameraMargin = 3

let private focusPosition session =
    match session.Modal with
    | LookMode cursor
    | TargetMode cursor -> cursor
    | _ -> session.State.Player.Position

let private clampCameraAxis current focus viewportSize worldSize =
    let effectiveMargin =
        cameraMargin
        |> min (max 0 ((viewportSize - 1) / 2))

    let minFocus = current + effectiveMargin
    let maxFocus = current + viewportSize - effectiveMargin - 1
    let maxCamera = max 0 (worldSize - viewportSize)

    let next =
        if focus < minFocus then
            focus - effectiveMargin
        elif focus > maxFocus then
            focus - viewportSize + effectiveMargin + 1
        else
            current

    max 0 (min maxCamera next)

let private adjustCamera columns rows camera session =
    let focus = focusPosition session

    { X = clampCameraAxis camera.X focus.X columns session.State.Map.Width
      Y = clampCameraAxis camera.Y focus.Y rows session.State.Map.Height }

let init _ =
    let session = initialSession ()

    { Session = session
      Camera = adjustCamera maxColumns maxRows { X = 0; Y = 0 } session
      ViewportColumns = maxColumns
      ViewportRows = maxRows
      Effects = []
      EffectId = 0 },
    Cmd.none

let private showEffects playSound events model =
    let effects =
        events |> List.filter (function PlaySound PlayerHurt | AnimateProjectile _ -> true | _ -> false)

    let nextModel = { model with Effects = effects; EffectId = model.EffectId + 1 }
    let clear =
        if List.isEmpty effects then
            Cmd.none
        else
            Cmd.OfAsyncImmediate.perform
                (fun effectId -> async {
                    do! Async.Sleep 400
                    return effectId
                })
                nextModel.EffectId
                ClearEffects

    let sounds =
        events
        |> List.choose (function PlaySound ((AttackHit | AttackKill) as cue) -> Some cue | _ -> None)

    let play =
        if List.isEmpty sounds then Cmd.none else Cmd.ofEffect (fun _ -> List.iter playSound sounds)

    nextModel, Cmd.batch [ clear; play ]

let update playSound message model =
    match message with
    | NewGame when model.Session.State.Player.Hp <= 0 ->
        let session = initialSession ()

        { model with
            Session = session
            Camera = adjustCamera model.ViewportColumns model.ViewportRows { X = 0; Y = 0 } session
            Effects = []
            EffectId = model.EffectId + 1 },
        Cmd.none
    | NewGame ->
        model, Cmd.none
    | ResizeViewport (columns, rows) ->
        let columns = max 1 (min maxColumns columns)
        let rows = max 1 (min maxRows rows)

        if columns = model.ViewportColumns && rows = model.ViewportRows then
            model, Cmd.none
        else
            { model with
                ViewportColumns = columns
                ViewportRows = rows
                Camera = adjustCamera columns rows model.Camera model.Session },
            Cmd.none
    | ClearEffects effectId when effectId = model.EffectId ->
        { model with Effects = [] }, Cmd.none
    | ClearEffects _ ->
        model, Cmd.none
    | KeyDown key ->
        let isRun = key.StartsWith("run:")
        let actualKey = if isRun then key[4..] else key
        let baseIntent = Spelunking.Web.Input.intentFromKey actualKey

        let intent =
            match isRun, model.Session.Modal, baseIntent with
            | true, NoModal, MoveCursor (dx, dy) -> Run(dx, dy)
            | _ -> normalizeIntent model.Session baseIntent

        let transition = applyIntent services intent model.Session

        let session =
            match transition.NextSession with
            | Some session -> session
            | None ->
                { model.Session with
                    State = Spelunk.Messages.addMessage "The browser session is still open." model.Session.State
                    Modal = NoModal }

        { model with
            Session = session
            Camera = adjustCamera model.ViewportColumns model.ViewportRows model.Camera session }
        |> showEffects playSound transition.Events
