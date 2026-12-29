(* Composes world generation, simulation, and visibility into the game-facing state transitions. *)
module Spelunk.Domain
open System
open Spelunk.Config
open Spelunk.Messages
open Spelunk.Model
open Spelunk.Output
open Spelunk.Simulation
open Spelunk.Visibility
open Spelunk.World

type DomainUpdateResult =
    { State: GameState
      ProjectilePaths: Position list list
      Sounds: SoundCue list }

let private weaponFromTemplate (template: WeaponTemplate) =
    { Name = template.Name
      Range = template.Range
      Damage = template.Damage
      Ammo = template.Ammo }

let createMap () =
    createDungeon Random.Shared |> fst

let private advanceTurn state =
    let nextTurnCount = state.TurnCount + 1

    if nextTurnCount % 20 = 0 && state.Player.Hp > 0 && state.Player.Hp < state.Player.MaxHp then
        { state with
            TurnCount = nextTurnCount
            Player = { state.Player with Hp = min state.Player.MaxHp (state.Player.Hp + 10) } }
    else
        { state with TurnCount = nextTurnCount }

let private chooseWeightedMonsterTemplate
    (world: int)
    (templates: MonsterTemplate list)
    (random: System.Random)
    =
    let eligibleTemplates =
        templates
        |> List.filter (fun template ->
            template.Frequency > 0
            && world >= template.MinWorld
            && world <= template.MaxWorld)

    match eligibleTemplates with
    | [] -> None
    | _ ->
        let totalWeight = eligibleTemplates |> List.sumBy (fun template -> template.Frequency)
        let roll = random.Next(1, totalWeight + 1)

        let rec pick remainingWeight remainingTemplates =
            match remainingTemplates with
            | [] -> None
            | (template: MonsterTemplate) :: tail ->
                let nextWeight = remainingWeight + template.Frequency

                if roll <= nextWeight then
                    Some template
                else
                    pick nextWeight tail

        pick 0 eligibleTemplates

let monsterFromTemplate id position (template: MonsterTemplate) : Actor =
    let meleeWeapon =
        template.MeleeWeapon
        |> Option.bind weaponTemplateByName
        |> Option.defaultValue (defaultMeleeWeaponTemplate ())
        |> weaponFromTemplate

    let rangedWeapon = template.RangedWeapon |> Option.bind weaponTemplateByName |> Option.map weaponFromTemplate

    { Id = id
      Name = template.Name
      Position = position
      Hp = template.MaxHp
      MaxHp = template.MaxHp
      Speed = template.Speed
      Strength = template.Strength
      Energy = 0
      VisionRadius = template.VisionRadius
      MeleeWeapon = meleeWeapon
      RangedWeapon = rangedWeapon
      Glyph = template.Glyph
      SpeechCue = template.SpeechCue
      Incarnation = 0
      RegenerationsRemaining = 0 }

let private createWorldState runSeed world player messages =
    // Derive a separate seed for each world so re-entering it after a rewind produces the same dungeon.
    let worldSeed = int ((int64 runSeed + int64 world * 1_000_003L) &&& 0x7fff_ffffL)
    let random = Random(worldSeed)
    let map, rooms = createDungeon random
    let spawnPoint =
        rooms
        |> List.tryHead
        |> Option.map roomCenter
        |> Option.defaultValue { X = 1; Y = 1 }

    let monsterSpawns =
        rooms
        |> List.skip 1
        |> List.filter (fun room -> not (pointInRoom room spawnPoint))
        |> List.map roomCenter

    let monsters =
        let templates = monsterTemplates ()
        let spawn = spawnSettings ()

        if List.isEmpty templates then
            []
        else
            let requestedCount =
                monsterSpawns.Length
                |> float
                |> (*) spawn.MonsterRoomDensity
                |> ceil
                |> int
                |> max 0
                |> min spawn.MaxMonsters

            let selectedSpawns =
                monsterSpawns
                |> List.sortBy (fun _ -> random.Next())
                |> List.truncate requestedCount

            selectedSpawns
            |> List.indexed
            |> List.choose (fun (index, spawnPoint) ->
                chooseWeightedMonsterTemplate world templates random
                |> Option.map (monsterFromTemplate (index + 1) spawnPoint))

    { World = world
      RunSeed = runSeed
      TurnCount = 0
      Map = map
      Player = { player with Position = spawnPoint; Energy = 0 }
      Monsters = monsters
      VisibleTiles = Array2D.create map.Height map.Width false
      ExploredTiles = Array2D.create map.Height map.Width false
      Messages = messages }
    |> computeVisibility

let private enterTardis state =
    createWorldState
        state.RunSeed
        (state.World + 1)
        state.Player
        [ "The Tardis hurtles through time and space and re-materialized." ]

let initialStateWithSeed runSeed =
    let startingMeleeWeapon = defaultMeleeWeaponTemplate () |> weaponFromTemplate
    let startingRangedWeapon = defaultRangedWeaponTemplate () |> weaponFromTemplate
    let player =
        { Id = 0
          Name = "scavenger"
          Position = { X = 1; Y = 1 }
          Hp = 100
          MaxHp = 100
          Speed = 100
          Strength = 100
          Energy = 0
          VisionRadius = (uiSettings ()).SightRadius
          MeleeWeapon = startingMeleeWeapon
          RangedWeapon = Some startingRangedWeapon
          Glyph = playerGlyphForIncarnation 0
          SpeechCue = None
          Incarnation = 0
          RegenerationsRemaining = 12 }

    let initial =
        createWorldState
            runSeed
            1
            player
            []

    { initial with
        Messages =
            "Move with WASD or arrow keys. Press Space to wait. Press Q to quit."
            :: initial.Messages }

let initialState () =
    initialStateWithSeed (Random.Shared.Next())

let private combineTurnMessages command (resolved: GameState) (monsterNotes: string list) (nextState: GameState) =
    match command, resolved.Messages, monsterNotes with
    | FireAt _, playerMessage :: priorMessages, firstMonsterNote :: remainingMonsterNotes ->
        let combinedMessage =
            String.concat " " (playerMessage :: firstMonsterNote :: remainingMonsterNotes)

        { nextState with
            Messages = combinedMessage :: priorMessages |> List.truncate 6 }
    | _ ->
        monsterNotes |> List.fold (fun acc note -> addMessage note acc) nextState

let updateDetailed command state =
    let resolved = Simulation.updateDetailed command state

    if not resolved.AdvancesTurn then
        { State = resolved.State
          ProjectilePaths = []
          Sounds = resolved.Sounds }
    elif resolved.State.Map.Tiles[resolved.State.Player.Position.Y, resolved.State.Player.Position.X] = Tardis then
        { State = enterTardis resolved.State
          ProjectilePaths = resolved.ProjectilePaths
          Sounds = resolved.Sounds }
    else
        let monsterTurn = runMonsterTurnDetailed resolved.State
        let before = resolved.State.Player
        let after = monsterTurn.State.Player
        let combinedState =
            combineTurnMessages command resolved.State monsterTurn.Notes monsterTurn.State
            |> advanceTurn
            |> computeVisibility

        { State = combinedState
          ProjectilePaths = resolved.ProjectilePaths @ monsterTurn.ProjectilePaths
          Sounds =
            [ yield! resolved.Sounds
              if after.Hp < before.Hp || after.Incarnation <> before.Incarnation then
                  yield PlayerHurt ] }

let update command state =
    (updateDetailed command state).State
