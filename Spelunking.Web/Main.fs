module Spelunking.Web.Main

open System
open System.Globalization
open System.Threading.Tasks
open Bolero
open Microsoft.AspNetCore.Components
open Microsoft.JSInterop
open Spelunk.Output
open Spelunking.Web

type MyApp() =
    inherit Component()

    let mutable disposed = false
    let mutable seed = None

    [<Inject>]
    member val JS: IJSRuntime = Unchecked.defaultof<_> with get, set

    [<Inject>]
    member val Navigation: NavigationManager = Unchecked.defaultof<_> with get, set

    member val private KeyboardReference: DotNetObjectReference<MyApp> option = None with get, set
    member val private Model: App.Model = Unchecked.defaultof<_> with get, set

    override this.OnInitialized() =
        base.OnInitialized()
        seed <-
            Uri(this.Navigation.Uri).Query.TrimStart('?').Split('&', StringSplitOptions.RemoveEmptyEntries)
            |> Array.tryPick (fun argument ->
                match argument.Split('=', 2) with
                | [| "seed"; value |] ->
                    match Int32.TryParse(value, NumberStyles.Integer, CultureInfo.InvariantCulture) with
                    | true, parsed -> Some parsed
                    | false, _ -> None
                | _ -> None)

        this.Model <- App.init seed |> fst

    member private this.PlayCombatSound(cue) =
        this.JS.InvokeVoidAsync("spelunk.playCombatSound", (cue = AttackKill)).AsTask() |> ignore

    member private this.DispatchMessage(message: App.Message) =
        if not disposed then
            let nextModel, commands = App.update seed this.PlayCombatSound message this.Model

            if not (obj.ReferenceEquals(nextModel, this.Model)) then
                this.Model <- nextModel
                this.StateHasChanged()

                if message = App.NewGame then
                    this.JS.InvokeVoidAsync("spelunk.focusGame").AsTask() |> ignore

            for command in commands do
                command (fun next -> this.DispatchAsync(next) |> ignore)

    member private this.DispatchAsync(message: App.Message) =
        if disposed then
            Task.CompletedTask
        else
            this.InvokeAsync(fun () -> this.DispatchMessage(message))

    [<JSInvokable>]
    member this.HandleKeyDown(key: string) =
        this.DispatchAsync(App.KeyDown key)

    [<JSInvokable>]
    member this.HandleViewportResize(columns: int, rows: int) =
        this.DispatchAsync(App.ResizeViewport(columns, rows))

    override this.OnAfterRenderAsync(firstRender) =
        if not firstRender then
            Task.CompletedTask
        else
            Spelunking.Web.Storage.configure this.JS

            let reference = DotNetObjectReference.Create(this)
            this.KeyboardReference <- Some reference

            Task.WhenAll(
                this.JS.InvokeVoidAsync("spelunk.setKeyboardReceiver", reference).AsTask(),
                this.JS.InvokeVoidAsync("spelunk.focusGame").AsTask())

    interface IDisposable with
        member this.Dispose() =
            disposed <- true

            this.KeyboardReference |> Option.iter (fun reference ->
                match this.JS with
                | :? IJSInProcessRuntime as js -> js.InvokeVoid("spelunk.disconnect")
                | _ -> ()

                reference.Dispose())

    override this.Render() =
        Render.view this.Model this.DispatchMessage
