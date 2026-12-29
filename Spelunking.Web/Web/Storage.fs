(* Persists the browser session in localStorage. *)
module Spelunking.Web.Storage

open Microsoft.JSInterop
open Spelunk.Model

let private storageKey = "spelunk.savegame"

let mutable private runtime: IJSInProcessRuntime option = None

let configure (js: IJSRuntime) =
    match js with
    | :? IJSInProcessRuntime as syncRuntime -> runtime <- Some syncRuntime
    | _ -> runtime <- None

let private storageRuntime () =
    match runtime with
    | Some js -> js
    | None -> invalidOp "Browser save storage is unavailable."

let saveGame (state: GameState, history: GameState list) =
    let js = storageRuntime ()
    let json = Spelunk.Save.serializeSession state history
    js.Invoke<obj>("localStorage.setItem", storageKey, json) |> ignore

let tryLoadGame () : (GameState * GameState list) option =
    let json = (storageRuntime ()).Invoke<string>("localStorage.getItem", storageKey)
    if isNull json then None else Spelunk.Save.deserializeSession json
