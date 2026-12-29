module Spelunking.Tests

open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open FsUnit.Xunit
open Spelunk.Application
open Spelunk.Combat
open Spelunk.Config
open Spelunk.Model
open Spelunk.Overlay
open Spelunk.Output
open Spelunk.Services
open Spelunk.SessionActions
open Spelunk.SessionHistory
open Spelunk.Simulation
open Spelunk.Visibility
open Spelunk.World
open Xunit

let private weapon name range damage ammo : Weapon =
    { Spelunk.Model.Weapon.Name = name
      Range = range
      Damage = damage
      Ammo = ammo }

let private actor id name x y hp maxHp speed strength energy glyph : Actor =
    { Spelunk.Model.Actor.Id = id
      Name = name
      Position = { X = x; Y = y }
      Hp = hp
      MaxHp = maxHp
      Speed = speed
      Strength = strength
      Energy = energy
      VisionRadius = 12
      LastSeenPlayer = None
      MeleeWeapon = weapon "Rusty knife" 1 10 None
      RangedWeapon = Some (weapon "Rusty raygun" 8 20 None)
      Glyph = int glyph
      SpeechCue = None
      Incarnation = 0
      RegenerationsRemaining = 0 }

let private withWeapons (meleeWeapon: Weapon) (rangedWeapon: Weapon) (actor: Actor) : Actor =
    { actor with
        MeleeWeapon = meleeWeapon
        RangedWeapon = Some rangedWeapon }

let private withGlyphCode glyph (actor: Actor) : Actor =
    { actor with Glyph = glyph }

let private map width height defaultTile =
    { Width = width
      Height = height
      Tiles = Array2D.create height width defaultTile }

let private state width height =
    let dungeon = map width height Floor

    { World = 1
      RunSeed = 42
      TurnCount = 0
      Map = dungeon
      Player = actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
      Monsters = []
      VisibleTiles = Array2D.create height width false
      ExploredTiles = Array2D.create height width false
      Messages = [] }

let private session gameState =
    { State = gameState
      Modal = NoModal
      History = [] }

let private testServices loadedState loadedHistory =
    { SaveGame = fun _ -> ()
      TryLoadGame = fun () -> Some(loadedState, loadedHistory)
      Speak = fun _ -> () }

let private inertServices =
    { SaveGame = fun _ -> ()
      TryLoadGame = fun () -> None
      Speak = fun _ -> () }

let private failingSaveServices : Services =
    { SaveGame = fun (_: GameState * GameState list) -> raise (Exception("disk full"))
      TryLoadGame = fun () -> None
      Speak = fun _ -> () }

let private failingLoadServices : Services =
    { SaveGame = fun _ -> ()
      TryLoadGame = fun () -> raise (Exception("corrupt file"))
      Speak = fun _ -> () }

let private withSavePaths test =
    let fixtureRoot = Path.Combine(AppContext.BaseDirectory, $"save-test-{Guid.NewGuid():N}")
    let profile = Path.Combine(fixtureRoot, "profile")
    let legacy = Path.Combine(fixtureRoot, "legacy")
    Directory.CreateDirectory(fixtureRoot) |> ignore

    try
        test (Path.Combine(profile, "savegame.json")) (Path.Combine(legacy, "savegame.json"))
    finally
        for directory in [ profile; legacy ] do
            if Directory.Exists directory then
                for file in Directory.EnumerateFiles directory do File.Delete file
                Directory.Delete directory

        Directory.Delete fixtureRoot

let private assertStateEqual actual expected =
    actual.World |> should equal expected.World
    actual.RunSeed |> should equal expected.RunSeed
    actual.TurnCount |> should equal expected.TurnCount
    actual.Map |> should equal expected.Map
    actual.Player |> should equal expected.Player
    actual.Monsters |> should equal expected.Monsters
    actual.VisibleTiles |> should equal expected.VisibleTiles
    actual.ExploredTiles |> should equal expected.ExploredTiles
    actual.Messages |> should equal expected.Messages

[<Fact>]
let ``damageFor maps strength bands to whole-point damage`` () =
    let weak = actor 1 "weak" 0 0 5 5 100 1 0 'w'
    let baseline = actor 2 "baseline" 0 0 5 5 100 100 0 'b'
    let strong = actor 3 "strong" 0 0 5 5 100 101 0 's'
    let elite = actor 4 "elite" 0 0 5 5 100 200 0 'e'

    damageFor weak |> should equal 10
    damageFor baseline |> should equal 10
    damageFor strong |> should equal 20
    damageFor elite |> should equal 20

[<Fact>]
let ``save and load round-trip game state and history`` () =
    let original =
        { state 4 4 with
            TurnCount = 7
            Player =
                { actor 0 "scavenger" 2 1 80 100 100 100 0 '@' with
                    Glyph = playerGlyphForIncarnation 2
                    Incarnation = 2
                    RegenerationsRemaining = 10 }
            Monsters = [ actor 1 "Cyberman" 3 3 20 30 50 70 40 'C' |> withGlyphCode 260 ]
            Messages = [ "You shoot the Cyberman."; "The Cyberman hits you." ] }

    let original =
        { original with
            VisibleTiles =
                array2D [ [ true; true; false; false ]
                          [ true; true; false; false ]
                          [ false; false; false; false ]
                          [ false; false; false; false ] ]
            ExploredTiles =
                array2D [ [ true; true; true; false ]
                          [ true; true; true; false ]
                          [ false; false; false; false ]
                          [ false; false; false; false ] ] }

    let prior = { original with TurnCount = 6; Messages = [ "Previous turn." ] }

    withSavePaths (fun path legacy ->
        Spelunk.Save.saveGameAt path original [ prior ]

        Assert.DoesNotContain("\n", File.ReadAllText(path))
        let loadedState, loadedHistory = Spelunk.Save.tryLoadGameFrom path legacy |> Option.get
        assertStateEqual loadedState original
        loadedHistory.Length |> should equal 1
        assertStateEqual loadedHistory.Head prior)

[<Fact>]
let ``desktop save loading falls back to legacy only when the per-user save is absent`` () =
    withSavePaths (fun path legacy ->
        let previous = state 3 3
        let current = { previous with TurnCount = 1 }

        Spelunk.Save.tryLoadGameFrom path legacy |> should equal None
        Spelunk.Save.saveGameAt legacy previous []
        Assert.True(Spelunk.Save.tryLoadGameFrom path legacy = Some(previous, []))
        File.Exists path |> should equal false

        Spelunk.Save.saveGameAt path current [ previous ]
        Assert.True(Spelunk.Save.tryLoadGameFrom path legacy = Some(current, [ previous ]))

        File.WriteAllText(path, "{")
        Assert.ThrowsAny<JsonException>(fun () -> Spelunk.Save.tryLoadGameFrom path legacy |> ignore) |> ignore)

[<Fact>]
let ``desktop save replacement leaves the previous save intact if its file is locked`` () =
    withSavePaths (fun path legacy ->
        let original = state 3 3
        let next = { original with TurnCount = 1 }
        Spelunk.Save.saveGameAt path original []

        if OperatingSystem.IsWindows() then
            use heldOpen = File.Open(path, FileMode.Open, FileAccess.Read, FileShare.Read)
            match Record.Exception(Action(fun () -> Spelunk.Save.saveGameAt path next [ original ])) with
            | :? IOException
            | :? UnauthorizedAccessException -> ()
            | error -> failwithf "Expected a file access error, got %A." error

            Assert.True(Spelunk.Save.tryLoadGameFrom path legacy = Some(original, []))
            Directory.GetFiles(Path.GetDirectoryName(path)) |> should equal [| path |]

        Spelunk.Save.saveGameAt path next [ original ]
        Assert.True(Spelunk.Save.tryLoadGameFrom path legacy = Some(next, [ original ]))
        Directory.GetFiles(Path.GetDirectoryName(path)) |> should equal [| path |])

[<Theory>]
[<InlineData(1)>]
[<InlineData(99)>]
let ``the loader rejects unsupported versions before reading the game state`` version =
    let json = sprintf """{"Version":%d,"State":"different save layout"}""" version
    let error = Assert.Throws<InvalidOperationException>(fun () -> Spelunk.Save.deserializeSession json |> ignore)
    Assert.Contains($"Unsupported save version {version}.", error.Message)

[<Theory>]
[<InlineData("{}", "missing its version")>]
[<InlineData("null", "must contain a JSON object")>]
[<InlineData("{\"Version\":\"5\"}", "must be an integer")>]
[<InlineData("{\"Version\":5}", "missing its game state")>]
let ``malformed save envelopes report a load error`` (json: string) (message: string) =
    let error = Assert.Throws<InvalidOperationException>(fun () -> Spelunk.Save.deserializeSession json |> ignore)
    Assert.Contains(message, error.Message)

[<Fact>]
let ``the loader accepts an indented version 2 save with a character glyph`` () =
    let game = state 3 3
    let payload = JsonNode.Parse(Spelunk.Save.serializeSession game []).AsObject()
    payload.Remove("Version") |> ignore
    payload["version"] <- JsonValue.Create(2)

    let oldState = payload["State"].AsObject()
    oldState.Remove("RunSeed") |> ignore
    let player = oldState["Player"].AsObject()
    player["Glyph"] <- JsonValue.Create("@")
    for field in [ "VisionRadius"; "Incarnation"; "RegenerationsRemaining" ] do
        player.Remove(field) |> ignore

    let oldJson = payload.ToJsonString(JsonSerializerOptions(WriteIndented = true))
    let loaded, history = Spelunk.Save.deserializeSession oldJson |> Option.get
    let loadedAgain, _ = Spelunk.Save.deserializeSession oldJson |> Option.get
    assertStateEqual loaded { game with RunSeed = loadedAgain.RunSeed }
    history |> should be Empty

[<Fact>]
let ``embedded settings load without a file beside the application`` () =
    File.Exists(Path.Combine(AppContext.BaseDirectory, "Appsettings.json")) |> should equal false
    (uiSettings ()).SightRadius |> should equal 12
    (dungeonConfig ()).MapWidth |> should equal 400
    (windowSettings ()).TileFontPath |> should equal (Some "Fonts/WhoTiles.font")

[<Fact>]
let ``monster data loads numeric glyph codes`` () =
    let dalek = monsterTemplates () |> List.find (fun monster -> monster.Name = "Dalek")

    dalek.Glyph |> should equal 68

[<Fact>]
let ``a monster with a blank ranged weapon closes distance for melee`` () =
    let template = monsterTemplates () |> List.find (fun monster -> monster.Name = "Raston Warrior Robot")
    let robot = Spelunk.Domain.monsterFromTemplate 1 { X = 1; Y = 0 } template
    let game =
        { state 10 1 with
            Player = actor 0 "scavenger" 8 0 100 100 100 100 0 '@'
            Monsters = [ robot ] }

    let result = runMonsterTurnDetailed game

    robot.RangedWeapon |> should equal None
    result.State.Monsters.Head.Position |> should equal { X = 6; Y = 0 }
    result.State.Player.Hp |> should equal 100
    result.ProjectilePaths |> should be Empty

[<Fact>]
let ``legacy saves strip fallback guns from melee-only monsters and their rewind snapshots`` () =
    let dalek =
        actor 2 "Dalek" 3 1 50 50 50 70 0 'D'
        |> withWeapons (weapon "Rusty Knife" 1 10 None) (weapon "Exterminator" 6 30 (Some 19))

    let game =
        { state 4 3 with
            TurnCount = 1
            Monsters = [ actor 1 "Raston Warrior Robot" 2 1 40 40 500 40 0 'R'; dalek ] }

    let payload = JsonNode.Parse(Spelunk.Save.serializeSession game [ { game with TurnCount = 0 } ])
    payload["Version"] <- JsonValue.Create(3)

    for snapshot in payload["State"] :: (payload["History"].AsArray() |> Seq.toList) do
        for monster in snapshot["Monsters"].AsArray() do
            monster.AsObject().Remove("VisionRadius") |> ignore

    let loaded, history = Spelunk.Save.deserializeSession (payload.ToJsonString()) |> Option.get
    let visionByName = monsterTemplates () |> List.map (fun monster -> monster.Name, monster.VisionRadius) |> Map.ofList

    for snapshot in loaded :: history do
        snapshot.Monsters[0].RangedWeapon |> should equal None
        snapshot.Monsters[1].RangedWeapon |> should equal dalek.RangedWeapon
        snapshot.Player.RangedWeapon |> should equal game.Player.RangedWeapon
        snapshot.Monsters[0].VisionRadius |> should equal visionByName["Raston Warrior Robot"]
        snapshot.Monsters[1].VisionRadius |> should equal visionByName["Dalek"]

[<Fact>]
let ``a full map and ten rewind snapshots round-trip with an unequipped monster`` () =
    let game =
        { state 400 200 with
            TurnCount = 10
            Monsters =
                [ { actor 1 "Raston Warrior Robot" 2 1 40 40 500 40 0 'R' with
                      RangedWeapon = None
                      VisionRadius = 39
                      LastSeenPlayer = Some { X = 9; Y = 4 } } ] }

    game.Map.Tiles[199, 398] <- Wall
    game.Map.Tiles[199, 399] <- Tardis
    game.VisibleTiles[199, 399] <- true
    game.ExploredTiles[199, 398] <- true
    let history = [ for turn in 9 .. -1 .. 0 -> { game with TurnCount = turn } ]

    let loaded, loadedHistory =
        Spelunk.Save.serializeSession game history |> Spelunk.Save.deserializeSession |> Option.get

    assertStateEqual loaded game
    List.iter2 assertStateEqual loadedHistory history

[<Fact>]
let ``a save with a run longer than its grid is rejected`` () =
    let payload = JsonNode.Parse(Spelunk.Save.serializeSession (state 3 3) [])
    payload["State"]["VisibleTilesRle"] <- JsonValue.Create("2147483647:1")

    Assert.Throws<InvalidOperationException>(fun () -> Spelunk.Save.deserializeSession (payload.ToJsonString()) |> ignore)
    |> ignore

[<Fact>]
let ``monster melee damage triggers player regeneration and changes glyph`` () =
    let player =
        { actor 0 "doctor" 1 1 10 100 100 100 0 '@' with
            Incarnation = 0
            RegenerationsRemaining = 2
            Glyph = playerGlyphForIncarnation 0 }

    let monster =
        actor 1 "Dalek" 2 2 100 100 100 100 0 'D'
        |> withWeapons (weapon "Exterminator claw" 1 200 None) (weapon "Exterminator" 8 20 None)

    let result =
        { state 4 4 with
            Player = player
            Monsters = [ monster ] }
        |> runMonsterTurnDetailed

    result.State.Player.Hp |> should equal 100
    result.State.Player.Incarnation |> should equal 1
    result.State.Player.RegenerationsRemaining |> should equal 1
    result.State.Player.Glyph |> should equal (playerGlyphForIncarnation 1)
    result.Notes |> should contain "The Dalek hits you and triggers your regeneration."

[<Fact>]
let ``monster ranged damage triggers player regeneration and changes glyph`` () =
    let player =
        { actor 0 "doctor" 1 1 10 100 100 100 0 '@' with
            Incarnation = 0
            RegenerationsRemaining = 1
            Glyph = playerGlyphForIncarnation 0 }

    let sniper =
        actor 1 "Dalek" 3 1 100 100 100 100 0 'D'
        |> withWeapons (weapon "Plunger" 1 1 None) (weapon "Exterminator" 8 200 None)

    let result =
        { state 5 5 with
            Player = player
            Monsters = [ sniper ] }
        |> runMonsterTurnDetailed

    result.State.Player.Hp |> should equal 100
    result.State.Player.Incarnation |> should equal 1
    result.State.Player.RegenerationsRemaining |> should equal 0
    result.State.Player.Glyph |> should equal (playerGlyphForIncarnation 1)
    result.Notes |> should contain "The Dalek shoots you and triggers your regeneration."

[<Fact>]
let ``recordAction only stores turn-taking commands`` () =
    let baseSession = session (state 3 3)

    let moved = recordAction (Move(1, 0)) baseSession
    let waited = recordAction Wait baseSession
    let fired = recordAction (FireAt { X = 2; Y = 2 }) baseSession

    moved.History.Length |> should equal 1
    waited.History.Length |> should equal 1
    fired.History.Length |> should equal 1

[<Fact>]
let ``run continues through a corridor until a branch appears`` () =
    let dungeon = map 5 5 Wall

    [ (1, 2); (2, 2); (3, 2); (4, 2); (4, 1); (4, 3) ]
    |> List.iter (fun (x, y) -> dungeon.Tiles[y, x] <- Floor)

    let startState =
        { state 5 5 with
            Map = dungeon
            Player = actor 0 "scavenger" 1 2 100 100 100 100 0 '@' }

    let startSession = session startState
    let transition = applyIntent inertServices (Run(1, 0)) startSession
    let nextSession = transition.NextSession.Value

    nextSession.State.Player.Position |> should equal { X = 4; Y = 2 }
    nextSession.State.TurnCount |> should equal 3
    nextSession.History |> List.map (fun snapshot -> snapshot.TurnCount) |> should equal [ 2; 1; 0 ]

    let rewound = rewindSession 1 nextSession
    rewound.State.Player.Position |> should equal { X = 3; Y = 2 }
    rewound.State.TurnCount |> should equal 2

[<Fact>]
let ``run follows corridor bends to the dead end`` () =
    let dungeon = map 8 8 Wall

    [ for x in 1 .. 5 do (x, 1)
      for y in 2 .. 5 do (5, y)
      (6, 5) ]
    |> List.iter (fun (x, y) -> dungeon.Tiles[y, x] <- Floor)

    let game = { state 8 8 with Map = dungeon }
    let result = applyIntent inertServices (Run(1, 0)) (session game)
    result.NextSession.Value.State.Player.Position |> should equal { X = 6; Y = 5 }

[<Fact>]
let ``run stops when a monster becomes visible`` () =
    let dungeon = map 6 5 Wall

    [ (1, 2); (2, 2); (3, 2); (4, 2); (4, 1) ]
    |> List.iter (fun (x, y) -> dungeon.Tiles[y, x] <- Floor)

    let lurkingMonster = actor 1 "Dalek" 4 1 100 100 100 100 0 'D'

    let startState =
        { state 6 5 with
            Map = dungeon
            Player = actor 0 "scavenger" 1 2 100 100 100 100 0 '@'
            Monsters = [ lurkingMonster ] }
        |> computeVisibility

    startState.VisibleTiles[1, 4] |> should equal false

    let result = applyIntent inertServices (Run(1, 0)) (session startState)
    let nextSession = result.NextSession.Value

    nextSession.State.Player.Position |> should equal { X = 2; Y = 2 }
    nextSession.History.Length |> should equal 1

[<Fact>]
let ``held movement is interrupted when a monster comes into view but not while it stays visible`` () =
    let game =
        { state 40 1 with
            Player = actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
            Monsters = [ actor 1 "Dalek" 30 0 100 100 0 100 0 'D' ] }
        |> computeVisibility

    let before = session game
    let first = applyIntent inertServices (Run(1, 0)) before
    let spotted = first.NextSession.Value

    spotted.State.VisibleTiles[0, 30] |> should equal true
    interruptsHeldMovement before spotted first.Events |> should equal true

    let second = applyIntent inertServices (Act(Move(1, 0))) spotted
    interruptsHeldMovement spotted second.NextSession.Value second.Events |> should equal false

[<Fact>]
let ``held movement is interrupted by damage and by a new world`` () =
    let before = state 5 5 |> session
    let nextWorld = { before with State = { before.State with World = 2 } }

    interruptsHeldMovement before before [] |> should equal false
    interruptsHeldMovement before before [ PlaySound PlayerHurt ] |> should equal true
    interruptsHeldMovement before nextWorld [] |> should equal true

[<Fact>]
let ``held movement is interrupted after firing from target mode`` () =
    let before = { session (state 10 1) with Modal = TargetMode { X = 1; Y = 0 } }
    interruptsHeldMovement before { before with Modal = NoModal } [] |> should equal true

[<Fact>]
let ``run forwards projectile and damage events from each step`` () =
    let startState =
        { state 5 1 with
            Player = actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
            Monsters = [ actor 1 "Dalek" 4 0 100 100 100 100 0 'D' ] }
        |> computeVisibility

    let transition = applyIntent inertServices (Run(1, 0)) (session startState)

    transition.NextSession.Value.State.Player.Hp |> should equal 50
    transition.Events
    |> should equal
        [ PlaySound PlayerHurt
          AnimateProjectile [ { X = 3; Y = 0 }; { X = 2; Y = 0 }; { X = 1; Y = 0 } ]
          PlaySound PlayerHurt
          AnimateProjectile [ { X = 3; Y = 0 }; { X = 2; Y = 0 } ]
          PlaySound PlayerHurt ]

[<Fact>]
let ``running into the Tardis clears projectile paths from the previous world`` () =
    let dungeon = map 6 1 Floor
    dungeon.Tiles[0, 3] <- Tardis

    let startState =
        { state 6 1 with
            Map = dungeon
            Player = actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
            Monsters = [ actor 1 "Dalek" 5 0 100 100 100 100 0 'D' ] }
        |> computeVisibility

    let transition = applyIntent inertServices (Run(1, 0)) (session startState)

    transition.NextSession.Value.State.World |> should equal 2
    transition.NextSession.Value.State.Player.Hp |> should equal 60
    transition.Events |> List.filter (function AnimateProjectile _ -> true | _ -> false) |> should be Empty

[<Fact>]
let ``a repeated melee hit emits a cue even when passive healing offsets the damage`` () =
    let startState =
        { state 3 3 with
            TurnCount = 18
            Monsters = [ actor 1 "Dalek" 2 1 100 100 100 100 0 'D' ] }

    let first = applyIntent inertServices (Act Wait) (session startState)
    let next = applyIntent inertServices (Act Wait) first.NextSession.Value

    next.NextSession.Value.State.Player.Hp |> should equal first.NextSession.Value.State.Player.Hp
    first.Events |> should equal [ PlaySound PlayerHurt ]
    next.Events |> should equal [ PlaySound PlayerHurt ]

[<Fact>]
let ``loading a save keeps one rewind snapshot for a run recorded as one turn`` () =
    let beforeRun = state 5 3
    let duringRun = { beforeRun with Player = { beforeRun.Player with Position = { X = 2; Y = 1 } } }
    let afterRun = { duringRun with TurnCount = 1; Player = { duringRun.Player with Position = { X = 3; Y = 1 } } }

    let loadedState, loadedHistory =
        Spelunk.Save.serializeSession afterRun [ duringRun; beforeRun ]
        |> Spelunk.Save.deserializeSession
        |> Option.get

    let rewound = rewindSession 1 { session loadedState with History = loadedHistory }

    loadedHistory.Length |> should equal 1
    rewound.State.TurnCount |> should equal 0
    rewound.State.Player.Position |> should equal beforeRun.Player.Position

[<Fact>]
let ``rewindSession restores the requested earlier state`` () =
    let latest = { state 3 3 with TurnCount = 10; Messages = [ "Latest" ] }
    let fiveTurnsBack = { latest with TurnCount = 5; Messages = [ "Five turns back" ] }
    let twoTurnsBack = { latest with TurnCount = 8; Messages = [ "Two turns back" ] }

    let rewound =
        { State = latest
          Modal = TimeShiftPrompt "5"
          History = [ twoTurnsBack; fiveTurnsBack ] }
        |> rewindSession 2

    rewound.State.TurnCount |> should equal 5
    rewound.State.Messages.Head.StartsWith("The time shifter drags you back 2 turns.") |> should equal true
    rewound.History.Length |> should equal 0
    rewound.Modal |> should equal NoModal

[<Fact>]
let ``rewindSession refuses to undo a regeneration`` () =
    let current =
        { state 3 3 with
            TurnCount = 10
            Player =
                { (state 3 3).Player with
                    Incarnation = 1
                    RegenerationsRemaining = 11
                    Glyph = playerGlyphForIncarnation 1 }
            Messages = [ "Regenerated" ] }

    let beforeRegeneration =
        { current with
            TurnCount = 9
            Player =
                { current.Player with
                    Incarnation = 0
                    RegenerationsRemaining = 12
                    Glyph = playerGlyphForIncarnation 0 }
            Messages = [ "Before regeneration" ] }

    let rewound =
        { State = current
          Modal = TimeShiftPrompt "1"
          History = [ beforeRegeneration ] }
        |> rewindSession 1

    rewound.State.TurnCount |> should equal 10
    rewound.State.Player.Incarnation |> should equal 1
    rewound.State.Messages.Head |> should equal "The time shifter cannot reach before your regeneration."
    rewound.State.Messages[1] |> should equal "The shift is limited to the lifetime of this regeneration."
    rewound.History.Length |> should equal 1
    rewound.Modal |> should equal NoModal

[<Fact>]
let ``rewindSession clamps to states after the latest regeneration`` () =
    let current =
        { state 3 3 with
            TurnCount = 10
            Player =
                { (state 3 3).Player with
                    Incarnation = 1
                    RegenerationsRemaining = 11
                    Glyph = playerGlyphForIncarnation 1 }
            Messages = [ "Current" ] }

    let afterRegeneration =
        { current with
            TurnCount = 9
            Messages = [ "After regeneration" ] }

    let beforeRegeneration =
        { current with
            TurnCount = 8
            Player =
                { current.Player with
                    Incarnation = 0
                    RegenerationsRemaining = 12
                    Glyph = playerGlyphForIncarnation 0 }
            Messages = [ "Before regeneration" ] }

    let rewound =
        { State = current
          Modal = TimeShiftPrompt "2"
          History = [ afterRegeneration; beforeRegeneration ] }
        |> rewindSession 2

    rewound.State.TurnCount |> should equal 9
    rewound.State.Player.Incarnation |> should equal 1
    rewound.State.Messages.Head |> should equal "The time shifter drags you back 1 turn."
    rewound.State.Messages[1] |> should equal "The shift is limited to the lifetime of this regeneration."
    rewound.History.Length |> should equal 1
    rewound.Modal |> should equal NoModal

[<Fact>]
let ``time shifter overlay reports only rewindable turns after regeneration`` () =
    let current =
        { state 3 3 with
            TurnCount = 10
            Player =
                { (state 3 3).Player with
                    Incarnation = 1
                    RegenerationsRemaining = 11
                    Glyph = playerGlyphForIncarnation 1 } }

    let afterRegeneration =
        { current with
            TurnCount = 9 }

    let beforeRegeneration =
        { current with
            TurnCount = 8
            Player =
                { current.Player with
                    Incarnation = 0
                    RegenerationsRemaining = 12
                    Glyph = playerGlyphForIncarnation 0 } }

    let promptSession =
        { State = current
          Modal = TimeShiftPrompt ""
          History = [ afterRegeneration; beforeRegeneration ] }

    let availableLine =
        match overlayViewModel promptSession with
        | Some { Panel = Some panel } ->
            panel.Lines
            |> List.find (fun line -> line.StartsWith("Available:"))
        | _ ->
            failwith "Expected time shifter overlay."

    availableLine |> should equal "Available: 1"

[<Fact>]
let ``computeVisibility blocks line of sight through walls and retains explored tiles`` () =
    let dungeon = map 5 3 Floor
    dungeon.Tiles[1, 2] <- Wall

    let initial =
        { state 5 3 with
            Map = dungeon
            Player = actor 0 "scavenger" 0 1 100 100 100 100 0 '@'
            ExploredTiles =
                array2D [ [ false; false; false; false; false ]
                          [ false; true; false; false; true ]
                          [ false; false; false; false; false ] ] }

    let visible = computeVisibility initial

    visible.VisibleTiles[1, 1] |> should equal true
    visible.VisibleTiles[1, 4] |> should equal false
    visible.ExploredTiles[1, 1] |> should equal true
    visible.ExploredTiles[1, 4] |> should equal true

[<Fact>]
let ``time shifter prompt confirm rewinds the requested number of turns`` () =
    let current = { state 3 3 with TurnCount = 10; Messages = [ "Current" ] }
    let prior = { current with TurnCount = 6; Messages = [ "Earlier" ] }
    let promptSession =
        { State = current
          Modal = TimeShiftPrompt "1"
          History = [ prior ] }

    let transition = applyIntent inertServices Confirm promptSession

    match transition.NextSession with
    | Some nextSession ->
        nextSession.State.TurnCount |> should equal 6
        nextSession.Modal |> should equal NoModal
    | None ->
        failwith "Time shifter should not exit the game."

[<Fact>]
let ``load game intent uses the services boundary`` () =
    let loaded = { state 4 4 with TurnCount = 12; Messages = [ "Loaded state" ] }
    let transition = applyIntent (testServices loaded []) LoadGame (session (state 4 4))

    match transition.NextSession with
    | Some nextSession ->
        nextSession.State.TurnCount |> should equal 12
        nextSession.Modal |> should equal NoModal
        nextSession.State.Messages.Head |> should equal "Game loaded."
    | None ->
        failwith "Load should not exit the game."

[<Fact>]
let ``look confirm advances to the next visible object and then closes`` () =
    let dungeon = map 6 3 Floor
    dungeon.Tiles[1, 5] <- Wall

    let lookoutMonster = actor 1 "Dalek" 3 1 50 50 50 70 0 'D'
    let lookState =
        { state 6 3 with
            Map = dungeon
            Player = actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
            Monsters = [ lookoutMonster ] }
        |> computeVisibility

    let opened =
        applyIntent inertServices OpenLook (session lookState)
        |> fun transition -> transition.NextSession.Value

    let atMonster =
        applyIntent inertServices (MoveCursor(1, 0)) opened
        |> fun transition -> transition.NextSession.Value

    let atWall =
        applyIntent inertServices Confirm atMonster
        |> fun transition -> transition.NextSession.Value

    let closed =
        applyIntent inertServices Confirm atWall
        |> fun transition -> transition.NextSession.Value

    atMonster.Modal |> should equal (LookMode { X = 3; Y = 1 })
    atWall.Modal |> should equal (LookMode { X = 5; Y = 1 })
    closed.Modal |> should equal NoModal

[<Fact>]
let ``melee kill grants player the monster max hp boost`` () =
    let injuredPlayer = actor 0 "scavenger" 1 1 80 100 100 100 0 '@'
    let target = actor 1 "Cyberman" 2 1 10 30 50 70 0 'C'
    let game =
        { state 4 4 with
            Player = injuredPlayer
            Monsters = [ target ] }

    let next = Spelunk.Domain.update (Move(1, 0)) game

    next.Player.Hp |> should equal 95
    next.Monsters |> should be Empty
    next.Messages.Head |> should equal "You kill the Cyberman."

[<Fact>]
let ``ranged attack stops at walls and does not hit monsters beyond them`` () =
    let dungeon = map 5 1 Floor
    dungeon.Tiles[0, 2] <- Wall
    let target = actor 1 "Dalek" 4 0 50 50 50 70 0 'D'
    let game =
        { state 5 1 with
            Map = dungeon
            Player =
                actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
                |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 8 20 (Some 3))
            Monsters = [ target ] }

    let next = update (FireAt { X = 4; Y = 0 }) game

    next.Messages.Head |> should equal "Your Rusty raygun blasts the wall."
    next.Player.RangedWeapon |> Option.bind (fun equipped -> equipped.Ammo) |> should equal (Some 2)
    next.Monsters.Head.Hp |> should equal 50

[<Fact>]
let ``ranged attack consumes ammo on hit`` () =
    let target = actor 1 "Dalek" 3 0 70 70 50 70 0 'D'
    let game =
        { state 5 1 with
            Player =
                actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
                |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 8 20 (Some 2))
            Monsters = [ target ] }

    let next = update (FireAt { X = 3; Y = 0 }) game

    next.Player.RangedWeapon |> Option.bind (fun equipped -> equipped.Ammo) |> should equal (Some 1)
    next.Monsters.Head.Hp |> should equal 50
    next.Messages.Head |> should equal "You shoot the Dalek."

[<Fact>]
let ``player ranged attack emits a projectile path to the first blocker`` () =
    let dungeon = map 5 1 Floor
    let target =
        actor 1 "Dalek" 3 0 50 50 50 70 0 'D'

    let startSession =
        { State =
            { state 5 1 with
                Player =
                    actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
                    |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 8 20 (Some 2))
                Monsters = [ target ] }
          Modal = NoModal
          History = [] }

    let transition = applyIntent inertServices (Act(FireAt { X = 4; Y = 0 })) startSession

    transition.Events
    |> List.exists (function
        | AnimateProjectile path -> path = [ { X = 1; Y = 0 }; { X = 2; Y = 0 }; { X = 3; Y = 0 } ]
        | _ -> false)
    |> should equal true

[<Fact>]
let ``player ranged attack animation continues to range limit on a miss`` () =
    let startSession =
        { State =
            { state 8 1 with
                Player =
                    actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
                    |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 5 20 (Some 2)) }
          Modal = NoModal
          History = [] }

    let transition = applyIntent inertServices (Act(FireAt { X = 2; Y = 0 })) startSession

    transition.Events
    |> List.exists (function
        | AnimateProjectile path ->
            path = [ { X = 1; Y = 0 }; { X = 2; Y = 0 }; { X = 3; Y = 0 }; { X = 4; Y = 0 }; { X = 5; Y = 0 } ]
        | _ -> false)
    |> should equal true

[<Fact>]
let ``ranged attack that cannot reach a monster reports falls short`` () =
    let target = actor 1 "Dalek" 6 0 50 50 50 70 0 'D'
    let game =
        { state 8 1 with
            Player =
                actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
                |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 5 20 (Some 2))
            Monsters = [ target ] }

    let next = update (FireAt { X = 5; Y = 0 }) game

    next.Messages.Head |> should equal "Your Rusty raygun falls short of the Dalek."

[<Fact>]
let ``moving onto the tardis generates the next world`` () =
    let dungeon = map 3 3 Floor
    dungeon.Tiles[1, 2] <- Tardis

    let game =
        { state 3 3 with
            World = 4
            Map = dungeon
            Player = actor 0 "scavenger" 1 1 75 100 100 100 0 '@'
            Monsters = [ actor 1 "Cyberman" 0 0 30 30 50 70 0 'C' ] }

    let next = Spelunk.Domain.update (Move(1, 0)) game

    next.World |> should equal 5
    next.Player.Hp |> should equal 75
    next.Player.Position |> should not' (equal { X = 2; Y = 1 })
    next.Messages.Head |> should equal "The Tardis hurtles through time and space and re-materialized."

[<Fact>]
let ``a run seed reproduces its map, Tardis, and monster roster`` () =
    let first = Spelunk.Domain.initialStateWithSeed 42
    let replay = Spelunk.Domain.initialStateWithSeed 42
    let different = Spelunk.Domain.initialStateWithSeed 43

    assertStateEqual replay first
    first.RunSeed |> should equal 42
    Assert.False(first.Map = different.Map)

[<Fact>]
let ``saving and rewinding a seeded run reproduces its next world`` () =
    let before = { state 3 3 with RunSeed = 8675309 }
    before.Map.Tiles[1, 2] <- Tardis

    let enter = applyIntent inertServices (Act(Move(1, 0)))
    let next = (enter (session before)).NextSession.Value
    let loaded, history = Spelunk.Save.serializeSession next.State next.History |> Spelunk.Save.deserializeSession |> Option.get
    let rewound = rewindSession 1 { session loaded with History = history }
    let replay = (enter rewound).NextSession.Value

    next.State.World |> should equal 2
    assertStateEqual rewound.State { before with Messages = rewound.State.Messages }
    assertStateEqual replay.State next.State

[<Fact>]
let ``createDungeon places exactly one tardis on a walkable tile`` () =
    let map, _ = createDungeon (Random(42))

    let tardisTiles =
        [ for y in 0 .. map.Height - 1 do
              for x in 0 .. map.Width - 1 do
                  if map.Tiles[y, x] = Tardis then
                      yield { X = x; Y = y } ]

    tardisTiles.Length |> should equal 1
    let tardis = tardisTiles.Head
    (tardis.X >= 0 && tardis.X < map.Width) |> should equal true
    (tardis.Y >= 0 && tardis.Y < map.Height) |> should equal true

[<Fact>]
let ``monster speed two hundred attacks twice in one turn when adjacent`` () =
    let fastMonster = actor 1 "Dalek" 2 1 5 5 200 100 0 'D'
    let game =
        { state 4 3 with
            Player = actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
            Monsters = [ fastMonster ] }

    let next = runMonsterTurn game

    next.Player.Hp |> should equal 80
    next.Messages |> List.filter (fun message -> message = "The Dalek hits you.") |> List.length |> should equal 2

[<Fact>]
let ``monster speed fifty acts every other turn`` () =
    let slowMonster = actor 1 "Cyberman" 2 1 5 5 50 100 0 'C'
    let game =
        { state 4 3 with
            Player = actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
            Monsters = [ slowMonster ] }

    let afterOneTurn = runMonsterTurn game
    let afterTwoTurns = runMonsterTurn afterOneTurn

    afterOneTurn.Player.Hp |> should equal 100
    afterOneTurn.Monsters.Head.Energy |> should equal 50
    afterTwoTurns.Player.Hp |> should equal 90

[<Fact>]
let ``monster turn notes follow acting order`` () =
    let dalek = actor 1 "Dalek" 0 1 50 50 100 100 0 'D'
    let cyberman = actor 2 "Cyberman" 2 1 50 50 100 100 0 'C'

    let game =
        { state 4 3 with
            Player = actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
            Monsters = [ dalek; cyberman ] }

    let result = runMonsterTurnDetailed game

    result.Notes |> should equal [ "The Dalek hits you."; "The Cyberman hits you." ]

[<Fact>]
let ``save game failure reports an error message`` () =
    let transition = applyIntent failingSaveServices SaveGame (session (state 3 3))

    match transition.NextSession with
    | Some nextSession ->
        nextSession.State.Messages.Head.StartsWith("Save failed: ") |> should equal true
        nextSession.Modal |> should equal NoModal
    | None ->
        failwith "Save should not exit the game."

[<Fact>]
let ``load game failure reports an error message`` () =
    let transition = applyIntent failingLoadServices LoadGame (session (state 3 3))

    match transition.NextSession with
    | Some nextSession ->
        nextSession.State.Messages.Head.StartsWith("Load failed: ") |> should equal true
        nextSession.Modal |> should equal NoModal
    | None ->
        failwith "Load should not exit the game."

[<Fact>]
let ``pressing quit while dead exits immediately`` () =
    let deadSession =
        session
            { state 3 3 with
                Player = actor 0 "scavenger" 1 1 0 100 100 100 0 '@' }

    let transition = applyIntent inertServices Quit deadSession

    transition.NextSession |> should equal None

[<Fact>]
let ``a fatal hit on a healing turn ends gameplay until a save is loaded`` () =
    let alive =
        { state 4 3 with
            TurnCount = 19
            Player = actor 0 "scavenger" 1 1 10 100 100 100 0 '@'
            Monsters = [ actor 1 "Dalek" 2 1 10 50 100 100 0 'D' ] }

    let dead = (applyIntent inertServices (Act Wait) (session alive)).NextSession.Value
    dead.State.Player.Hp |> should equal 0
    dead.State.TurnCount |> should equal 20

    let intents =
        [ yield! List.replicate 20 (Act Wait)
          Act(Move(1, 0))
          Act(FireAt { X = 2; Y = 1 })
          Run(0, 1)
          UseTimeShifter ]

    for intent in intents do
        let result = applyIntent inertServices intent dead
        result.NextSession |> should equal (Some dead)
        result.Events |> should be Empty

    for command in [ Wait; Move(1, 0); FireAt { X = 2; Y = 1 } ] do
        Spelunk.Domain.update command dead.State |> should equal dead.State

    let reloaded = (applyIntent (testServices alive []) LoadGame dead).NextSession.Value
    reloaded.State.Player.Hp |> should equal 10

[<Fact>]
let ``confirming a shot on the player's tile rejects it without advancing the turn`` () =
    let player =
        actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
        |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 3 20 (Some 2))

    let game =
        { state 4 3 with
            Player = player
            Monsters = [ actor 1 "Dalek" 2 1 50 50 100 100 0 'D' ] }

    let targeting = (applyIntent inertServices OpenTarget (session game)).NextSession.Value
    let transition = applyIntent inertServices Confirm targeting
    let next = transition.NextSession.Value

    assertStateEqual next.State { game with Messages = [ "Choose a direction to fire." ] }
    next.Modal |> should equal NoModal
    next.History |> should be Empty
    transition.Events |> should equal [ PlaySound UiClose ]

[<Fact>]
let ``target mode confirm out of range does not fire`` () =
    let distantMonster = actor 1 "Dalek" 8 1 50 50 50 70 0 'D'
    let targetSession =
        { State =
            { state 10 3 with
                Player =
                    actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
                    |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 3 20 None)
                Monsters = [ distantMonster ] }
          Modal = TargetMode { X = 8; Y = 1 }
          History = [] }

    let transition = applyIntent inertServices Confirm targetSession

    match transition.NextSession with
    | Some nextSession ->
        nextSession.State.Monsters.Head.Hp |> should equal 50
        nextSession.State.Messages.Head |> should equal "Rusty raygun cannot reach that far."
        nextSession.Modal |> should equal NoModal
    | None ->
        failwith "Target confirmation should not exit the game."

[<Fact>]
let ``target mode directional input fires immediately and closes`` () =
    let dalek = actor 1 "Dalek" 4 1 50 50 50 70 0 'D'
    let targetSession =
        { State =
            { state 8 3 with
                Player =
                    actor 0 "scavenger" 1 1 100 100 100 100 0 '@'
                    |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 5 20 (Some 2))
                Monsters = [ dalek ] }
          Modal = TargetMode { X = 1; Y = 1 }
          History = [] }

    let transition = applyIntent inertServices (MoveCursor(1, 0)) targetSession

    match transition.NextSession with
    | Some nextSession ->
        nextSession.Modal |> should equal NoModal
        nextSession.State.Monsters.Head.Hp |> should equal 30
        transition.Events
        |> List.exists (function
            | AnimateProjectile path -> path = [ { X = 2; Y = 1 }; { X = 3; Y = 1 }; { X = 4; Y = 1 } ]
            | _ -> false)
        |> should equal true
    | None ->
        failwith "Directional fire should not exit the game."

[<Fact>]
let ``a monster detects the player only within its configured vision radius`` () =
    let monster =
        { actor 1 "Dalek" 1 1 50 50 100 100 0 'D' with
            VisionRadius = 2
            RangedWeapon = Some (weapon "Exterminator" 8 20 (Some 2)) }

    let outside = { state 7 3 with Player = actor 0 "scavenger" 5 1 100 100 100 100 0 '@'; Monsters = [ monster ] }
    let idle = runMonsterTurnDetailed outside
    idle.State.Monsters |> should equal [ monster ]
    idle.ProjectilePaths |> should be Empty

    let inside = { idle.State with Player = { idle.State.Player with Position = { X = 3; Y = 1 } } }
    let fired = runMonsterTurnDetailed inside
    fired.State.Player.Hp |> should equal 80
    fired.ProjectilePaths |> should equal [ [ { X = 2; Y = 1 }; { X = 3; Y = 1 } ] ]

[<Fact>]
let ``a monster stays idle when a wall blocks its view of the player`` () =
    let monster =
        { actor 1 "Dalek" 1 1 50 50 100 100 0 'D' with
            RangedWeapon = Some (weapon "Exterminator" 8 20 (Some 2)) }

    let game = { state 7 3 with Player = actor 0 "scavenger" 5 1 100 100 100 100 0 '@'; Monsters = [ monster ] }
    game.Map.Tiles[1, 3] <- Wall
    let result = runMonsterTurnDetailed game

    result.State.Monsters |> should equal [ monster ]
    result.ProjectilePaths |> should be Empty
    result.Notes |> should be Empty

[<Fact>]
let ``line of sight is the same in both directions`` () =
    let dungeon = map 12 12 Floor
    let random = Random 7
    for _ in 1 .. 35 do
        dungeon.Tiles[random.Next 12, random.Next 12] <- Wall

    for a in 0 .. 143 do
        for b in 0 .. 143 do
            let first = { X = a % 12; Y = a / 12 }
            let second = { X = b % 12; Y = b / 12 }
            Assert.Equal(hasLineOfSight dungeon first second, hasLineOfSight dungeon second first)

[<Fact>]
let ``a monster that loses the player walks to the last seen tile and then stops`` () =
    let dungeon = map 9 7 Wall
    for x in 1 .. 5 do dungeon.Tiles[1, x] <- Floor
    for y in 2 .. 5 do dungeon.Tiles[y, 5] <- Floor
    let monster = { actor 1 "Yeti" 1 1 50 50 50 100 0 'Y' with RangedWeapon = None }
    let game = { state 9 7 with Map = dungeon; Player = actor 0 "scavenger" 5 1 100 100 100 100 0 '@'; Monsters = [ monster ] }

    // A speed 50 monster cannot act yet, but it still notices the player.
    let spotted = (runMonsterTurnDetailed game).State
    spotted.Monsters.Head.Position |> should equal monster.Position
    spotted.Monsters.Head.LastSeenPlayer |> should equal (Some { X = 5; Y = 1 })

    // Reduce the sight radius so the monster never regains sight on the way.
    let hidden =
        { spotted with
            Player = { spotted.Player with Position = { X = 5; Y = 5 } }
            Monsters = [ { spotted.Monsters.Head with VisionRadius = 2 } ] }

    let settled = [ 1 .. 12 ] |> List.fold (fun current _ -> (runMonsterTurnDetailed current).State) hidden
    settled.Monsters.Head.Position |> should equal { X = 5; Y = 1 }
    settled.Monsters.Head.LastSeenPlayer |> should equal None

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``bumping a wall or firing an empty weapon does not use a turn`` firing =
    let game = state 5 5
    game.Map.Tiles[1, 0] <- Wall
    let game = { game with Player = { game.Player with RangedWeapon = Some (weapon "Revolver" 4 10 (Some 0)) } }
    let command = if firing then FireAt { X = 3; Y = 1 } else Move(-1, 0)

    let result = applyIntent inertServices (Act command) (session game)
    let next = result.NextSession.Value
    next.State.TurnCount |> should equal 0
    next.History |> should be Empty
    next.State.Messages.Head |> should equal (if firing then "Revolver is out of ammo." else "You bump into rough stone.")

[<Fact>]
let ``inventory lists the equipped weapons and remaining ammo`` () =
    let game = state 3 3
    let player = game.Player |> withWeapons (weapon "Lirpa" 1 30 None) (weapon "Revolver" 4 10 (Some 7))
    let overlay = overlayViewModel { session { game with Player = player } with Modal = InventoryMode }
    let lines = overlay.Value.Panel.Value.Lines
    lines |> should contain "Melee: Lirpa (damage 30)"
    lines |> should contain "Ranged: Revolver (damage 10, range 4, ammo 7)"

[<Fact>]
let ``a monster moves toward a visible player off its firing axes`` () =
    let monster =
        { actor 1 "Dalek" 1 1 50 50 100 100 0 'D' with
            RangedWeapon = Some (weapon "Exterminator" 8 20 (Some 2)) }

    let game = { state 9 7 with Player = actor 0 "scavenger" 5 3 100 100 100 100 0 '@'; Monsters = [ monster ] }
    let result = runMonsterTurnDetailed game

    result.State.Monsters |> should equal [ { monster with Position = { X = 2; Y = 2 }; LastSeenPlayer = Some { X = 5; Y = 3 } } ]
    result.ProjectilePaths |> should be Empty
    result.State.Player.Hp |> should equal 100

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``consecutive hits and a kill each emit a combat cue`` ranged =
    let target = { X = (if ranged then 4 else 2); Y = 1 }
    let damage = if ranged then 20 else 10
    let game =
        { state 6 3 with
            Monsters = [ actor 1 "Dalek" target.X target.Y (damage * 3) (damage * 3) 0 70 0 'D' ] }

    let intent = Act (if ranged then FireAt target else Move(1, 0))
    let perform = applyIntent inertServices intent
    let first = perform (session game)
    let second = perform first.NextSession.Value
    let kill = perform second.NextSession.Value
    let sounds transition =
        transition.Events |> List.choose (function PlaySound cue -> Some cue | _ -> None)

    sounds first |> should equal [ AttackHit ]
    sounds second |> should equal [ AttackHit ]
    sounds kill |> should equal [ AttackKill ]
    kill.NextSession.Value.State.Monsters |> should be Empty

[<Fact>]
let ``monster ranged fire can hit another monster standing in the way`` () =
    let dalek =
        actor 1 "Dalek" 0 0 50 50 100 100 0 'D'
        |> withWeapons
            (weapon "Plunger" 1 10 None)
            (weapon "Exterminator" 6 30 (Some 2))

    let cyberman =
        actor 2 "Cyberman" 1 0 30 30 100 100 0 'C'
        |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 8 20 None)

    let game =
        { state 5 1 with
            Player = actor 0 "scavenger" 4 0 100 100 100 100 0 '@'
            Monsters = [ dalek; cyberman ] }

    let next = runMonsterTurn game
    let dalekAfter = next.Monsters |> List.find (fun monster -> monster.Id = 1)

    next.Monsters |> List.exists (fun monster -> monster.Id = 2) |> should equal false
    dalekAfter.RangedWeapon |> Option.bind (fun equipped -> equipped.Ammo) |> should equal (Some 1)
    next.Player.Hp |> should equal 100
    next.Messages.Head |> should equal "The Dalek shoots at you and blasts the Cyberman apart."

[<Fact>]
let ``player and monster ranged shots animate and share one message line for the turn`` () =
    let dalek =
        actor 1 "Dalek" 3 0 50 50 100 100 0 'D'
        |> withWeapons
            (weapon "Plunger" 1 10 None)
            (weapon "Exterminator" 6 20 (Some 2))

    let startSession =
        { State =
            { state 8 1 with
                Player =
                    actor 0 "scavenger" 0 0 100 100 100 100 0 '@'
                    |> withWeapons (weapon "Rusty knife" 1 10 None) (weapon "Rusty raygun" 6 20 (Some 2))
                Monsters = [ dalek ] }
          Modal = NoModal
          History = [] }

    let transition = applyIntent inertServices (Act(FireAt { X = 6; Y = 0 })) startSession
    let nextSession = transition.NextSession.Value

    nextSession.State.Messages.Head |> should equal "You shoot the Dalek. The Dalek shoots you."
    nextSession.State.Player.Hp |> should equal 80
    nextSession.State.Monsters.Head.Hp |> should equal 30
    (transition.Events |> List.filter (function | AnimateProjectile _ -> true | _ -> false) |> List.length)
    |> should equal 2

[<Fact>]
let ``time shifter prompt edits digits and cancel closes it`` () =
    let promptSession =
        { State = state 3 3
          Modal = TimeShiftPrompt ""
          History = [] }

    let afterOne =
        applyIntent inertServices (EnterDigit 1) promptSession
        |> fun transition -> transition.NextSession.Value

    let afterTwo =
        applyIntent inertServices (EnterDigit 2) afterOne
        |> fun transition -> transition.NextSession.Value

    let afterErase =
        applyIntent inertServices EraseDigit afterTwo
        |> fun transition -> transition.NextSession.Value

    let afterCancel =
        applyIntent inertServices Cancel afterErase
        |> fun transition -> transition.NextSession.Value

    afterOne.Modal |> should equal (TimeShiftPrompt "1")
    afterTwo.Modal |> should equal (TimeShiftPrompt "12")
    afterErase.Modal |> should equal (TimeShiftPrompt "1")
    afterCancel.Modal |> should equal NoModal

[<Fact>]
let ``time shifter prompt rejects turn counts above ten`` () =
    let current = { state 3 3 with TurnCount = 10; Messages = [ "Current" ] }
    let prior = { current with TurnCount = 9; Messages = [ "Prior" ] }

    let promptSession =
        { State = current
          Modal = TimeShiftPrompt "11"
          History = [ prior ] }

    let transition = applyIntent inertServices Confirm promptSession

    match transition.NextSession with
    | Some nextSession ->
        nextSession.State.TurnCount |> should equal 10
        nextSession.State.Messages.Head |> should equal "Enter a turn count from 1 to 10."
        nextSession.Modal |> should equal NoModal
    | None ->
        failwith "Time shifter should not exit the game."
