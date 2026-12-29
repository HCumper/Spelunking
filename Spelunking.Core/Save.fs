(* Persists and restores gameplay sessions as JSON without coupling the domain to file I/O. *)
module Spelunk.Save

open System
open System.IO
open System.Text
open System.Text.Json
open Spelunk.Model

module Dto =
    [<CLIMutable>]
    type SaveWeapon =
        { Name: string
          Range: int
          Damage: int
          Ammo: int option }

    [<CLIMutable>]
    type SaveActor =
        { Id: int
          Name: string
          X: int
          Y: int
          Hp: int
          MaxHp: int
          Speed: int
          Strength: int
          Energy: int
          VisionRadius: int option
          LastSeenPlayer: Position option
          MeleeWeapon: SaveWeapon
          RangedWeapon: SaveWeapon option
          Glyph: JsonElement
          SpeechCue: string option
          Incarnation: int
          RegenerationsRemaining: int }

    [<CLIMutable>]
    type SaveGameState =
        { World: int
          RunSeed: int option
          TurnCount: int
          MapWidth: int
          MapHeight: int
          TilesRle: string
          Player: SaveActor
          Monsters: SaveActor list
          VisibleTilesRle: string
          ExploredTilesRle: string
          Messages: string list }

    [<CLIMutable>]
    type SaveSession =
        { Version: int
          State: SaveGameState
          History: SaveGameState list }

let private options =
    JsonSerializerOptions(PropertyNameCaseInsensitive = true)

// Version 2 was the first format with the current world and per-actor weapon layout.
let private oldestSupportedSaveVersion = 2
let private optionalRangedWeaponVersion = 4
let private saveVersion = 7
let private saveFileName = "savegame.json"

let private monsterTemplatesByName =
    lazy
        (Spelunk.Config.monsterTemplates ()
         |> List.map (fun template -> template.Name, template)
         |> Map.ofList)

let private savePath () =
    let localData = Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData)
    if String.IsNullOrWhiteSpace localData then
        invalidOp "The per-user save folder is unavailable."

    Path.Combine(localData, "Spelunking", saveFileName)

let private tileToChar tile =
    match tile with
    | Wall -> '#'
    | Floor -> '.'
    | Tardis -> 'T'

let private charToTile glyph =
    match glyph with
    | '#' -> Wall
    | '.' -> Floor
    | 'T' -> Tardis
    | other -> invalidOp $"Unsupported tile glyph '{other}' in save file."

let private weaponToSave (weapon: Weapon) : Dto.SaveWeapon =
    { Name = weapon.Name
      Range = weapon.Range
      Damage = weapon.Damage
      Ammo = weapon.Ammo }

let private weaponFromSave (weapon: Dto.SaveWeapon) : Weapon =
    { Name = weapon.Name
      Range = weapon.Range
      Damage = weapon.Damage
      Ammo = weapon.Ammo }

let private glyphToSave glyph =
    JsonSerializer.SerializeToElement(glyph, options)

let private glyphFromSave (glyph: JsonElement) =
    match glyph.ValueKind with
    | JsonValueKind.Number ->
        match glyph.TryGetInt32() with
        | true, parsed when parsed >= 0 -> parsed
        | true, parsed -> invalidOp $"Invalid negative actor glyph code '{parsed}' in save file."
        | false, _ -> invalidOp "Invalid actor glyph code in save file."
    | JsonValueKind.String ->
        match glyph.GetString() with
        | null
        | "" -> int '?'
        | value ->
            match Int32.TryParse value with
            | true, parsed when parsed >= 0 -> parsed
            | true, parsed -> invalidOp $"Invalid negative actor glyph code '{parsed}' in save file."
            | false, _ when value.Length = 1 -> int value[0]
            | false, _ -> invalidOp $"Invalid actor glyph value '{value}' in save file."
    | JsonValueKind.Undefined
    | JsonValueKind.Null -> int '?'
    | _ -> invalidOp "Invalid actor glyph value in save file."

let private actorToSave (actor: Actor) : Dto.SaveActor =
    { Id = actor.Id
      Name = actor.Name
      X = actor.Position.X
      Y = actor.Position.Y
      Hp = actor.Hp
      MaxHp = actor.MaxHp
      Speed = actor.Speed
      Strength = actor.Strength
      Energy = actor.Energy
      VisionRadius = Some actor.VisionRadius
      LastSeenPlayer = actor.LastSeenPlayer
      MeleeWeapon = weaponToSave actor.MeleeWeapon
      RangedWeapon = Option.map weaponToSave actor.RangedWeapon
      Glyph = glyphToSave actor.Glyph
      SpeechCue = actor.SpeechCue
      Incarnation = actor.Incarnation
      RegenerationsRemaining = actor.RegenerationsRemaining }

let private actorFromSave defaultVisionRadius (actor: Dto.SaveActor) : Actor =
    { Id = actor.Id
      Name = actor.Name
      Position = { X = actor.X; Y = actor.Y }
      Hp = actor.Hp
      MaxHp = actor.MaxHp
      Speed = actor.Speed
      Strength = actor.Strength
      Energy = actor.Energy
      VisionRadius = defaultArg actor.VisionRadius defaultVisionRadius
      LastSeenPlayer = actor.LastSeenPlayer
      MeleeWeapon = weaponFromSave actor.MeleeWeapon
      RangedWeapon = Option.map weaponFromSave actor.RangedWeapon
      Glyph = glyphFromSave actor.Glyph
      SpeechCue = actor.SpeechCue
      Incarnation = actor.Incarnation
      RegenerationsRemaining = actor.RegenerationsRemaining }

let private encodeRuns (glyphs: char seq) : string =
    let folder (parts: string list, current: char option, count: int) glyph =
        match current with
        | Some active when active = glyph ->
            parts, current, count + 1
        | Some active ->
            (sprintf "%d:%c" count active) :: parts, Some glyph, 1
        | None ->
            parts, Some glyph, 1

    let parts, current, count =
        glyphs |> Seq.fold folder ([], None, 0)

    let finalParts =
        match current with
        | Some active -> (sprintf "%d:%c" count active) :: parts
        | None -> parts

    finalParts |> List.rev |> String.concat ";"

let private decodeRuns cellCount (encoded: string) =
    let glyphs = Array.zeroCreate<char> cellCount
    let mutable written = 0

    if not (String.IsNullOrWhiteSpace encoded) then
        for part in encoded.Split(';', StringSplitOptions.RemoveEmptyEntries) do
            let pieces = part.Split(':', 2)

            if pieces.Length <> 2 || pieces[1].Length <> 1 then
                invalidOp "Invalid run-length encoded save data."

            let count = Int32.Parse(pieces[0])
            if count < 0 || count > cellCount - written then
                invalidOp "Run-length encoded data size does not match save dimensions."

            Array.Fill(glyphs, pieces[1][0], written, count)
            written <- written + count

    if written <> cellCount then
        invalidOp "Run-length encoded data size does not match save dimensions."

    glyphs

let private gridToRle (grid: bool[,]) : string =
    seq {
        for y in 0 .. Array2D.length1 grid - 1 do
            for x in 0 .. Array2D.length2 grid - 1 do
                yield if grid[y, x] then '1' else '0'
    }
    |> encodeRuns

let private rleToGrid (height: int) (width: int) (encoded: string) : bool[,] =
    let glyphs = decodeRuns (Checked.(*) height width) encoded
    Array2D.init height width (fun y x -> glyphs[(y * width) + x] = '1')

let private mapToRle (tiles: Map) : string =
    seq {
        for y in 0 .. tiles.Height - 1 do
            for x in 0 .. tiles.Width - 1 do
                yield tileToChar tiles.Tiles[y, x]
    }
    |> encodeRuns

let private mapFromRle (width: int) (height: int) (encoded: string) : Map =
    let glyphs = decodeRuns (Checked.(*) height width) encoded
    let tiles =
        Array2D.init height width (fun y x ->
            glyphs[(y * width) + x] |> charToTile)

    { Width = width
      Height = height
      Tiles = tiles }

let private stateToSave (state: GameState) : Dto.SaveGameState =
    { World = state.World
      RunSeed = Some state.RunSeed
      TurnCount = state.TurnCount
      MapWidth = state.Map.Width
      MapHeight = state.Map.Height
      TilesRle = mapToRle state.Map
      Player = actorToSave state.Player
      Monsters = state.Monsters |> List.map actorToSave
      VisibleTilesRle = gridToRle state.VisibleTiles
      ExploredTilesRle = gridToRle state.ExploredTiles
      Messages = state.Messages }

let private stateFromSave removeLegacyRangedWeapons runSeed (state: Dto.SaveGameState) : GameState =
    let defaultVisionRadius = (Spelunk.Config.uiSettings ()).SightRadius
    let monsters =
        state.Monsters
        |> List.map (fun saved ->
            let template =
                if removeLegacyRangedWeapons || Option.isNone saved.VisionRadius then
                    monsterTemplatesByName.Value |> Map.tryFind saved.Name
                else
                    None

            let visionRadius = template |> Option.map (fun definition -> definition.VisionRadius) |> Option.defaultValue defaultVisionRadius
            let monster = actorFromSave visionRadius saved

            // The original save format could contain a fallback gun for a melee-only monster.
            if removeLegacyRangedWeapons
               && Option.exists (fun (definition: Spelunk.Config.MonsterTemplate) -> Option.isNone definition.RangedWeapon) template then
                { monster with RangedWeapon = None }
            else
                monster)

    { World = state.World
      RunSeed = defaultArg state.RunSeed runSeed
      TurnCount = state.TurnCount
      Map = mapFromRle state.MapWidth state.MapHeight state.TilesRle
      Player = actorFromSave defaultVisionRadius state.Player
      Monsters = monsters
      VisibleTiles = rleToGrid state.MapHeight state.MapWidth state.VisibleTilesRle
      ExploredTiles = rleToGrid state.MapHeight state.MapWidth state.ExploredTilesRle
      Messages = state.Messages }

let serializeSession (state: GameState) (history: GameState list) : string =
    let payload : Dto.SaveSession =
        { Version = saveVersion
          State = stateToSave state
          History = history |> List.map stateToSave }

    JsonSerializer.Serialize(payload, options)

let private readVersion (root: JsonElement) =
    if root.ValueKind <> JsonValueKind.Object then
        invalidOp "The save must contain a JSON object."

    let property =
        root.EnumerateObject()
        |> Seq.tryFindBack (fun field -> field.Name.Equals("Version", StringComparison.OrdinalIgnoreCase))

    match property with
    | None -> invalidOp "The save is missing its version."
    | Some field when field.Value.ValueKind = JsonValueKind.Number ->
        match field.Value.TryGetInt32() with
        | true, version when version >= oldestSupportedSaveVersion && version <= saveVersion -> version
        | true, version -> invalidOp $"Unsupported save version {version}. Supported versions are {oldestSupportedSaveVersion} through {saveVersion}."
        | false, _ -> invalidOp "The save version must be an integer."
    | Some _ -> invalidOp "The save version must be an integer."

let private legacyRunSeed (state: Dto.SaveGameState) =
    // Give unseeded saves a repeatable seed for future worlds using the recorded map.
    if String.IsNullOrEmpty state.TilesRle then
        state.World
    else
        state.TilesRle
        |> Seq.fold (fun seed glyph -> int ((31L * int64 seed + int64 (int glyph)) &&& 0x7fff_ffffL)) state.World

let deserializeSession (json: string) : (GameState * GameState list) option =
    use document = JsonDocument.Parse json
    let root = document.RootElement
    let version = readVersion root
    let loaded = root.Deserialize<Dto.SaveSession>(options)
    if obj.ReferenceEquals(loaded.State, null) || obj.ReferenceEquals(loaded.History, null) then
        invalidOp "The save is missing its game state or rewind history."

    let runSeed = loaded.State.RunSeed |> Option.defaultWith (fun () -> legacyRunSeed loaded.State)
    let restoreState = stateFromSave (version < optionalRangedWeaponVersion) runSeed

    // Older runs could store multiple position snapshots for one turn. Keep the earliest retained snapshot.
    let keepEarlierTurn (state: Dto.SaveGameState) history =
        match history with
        | (earlier: GameState) :: _ when
            state.World = earlier.World
            && state.TurnCount = earlier.TurnCount
            && state.Player.Incarnation = earlier.Player.Incarnation -> history
        | _ -> restoreState state :: history

    let history = List.foldBack keepEarlierTurn loaded.History []
    Some(restoreState loaded.State, history)

let saveGameAt (path: string) (state: GameState) (history: GameState list) =
    let bytes = Encoding.UTF8.GetBytes(serializeSession state history)
    let destination = Path.GetFullPath(path)
    let directory = Path.GetDirectoryName(destination)
    Directory.CreateDirectory(directory) |> ignore

    let temporary = Path.Combine(directory, $".{Path.GetFileName(destination)}.{Guid.NewGuid():N}.tmp")
    let file = new FileStream(temporary, FileMode.CreateNew, FileAccess.Write, FileShare.None)

    try
        do
            use output = file
            output.Write(bytes, 0, bytes.Length)
            output.Flush(true)

        File.Move(temporary, destination, true)
    finally
        File.Delete(temporary)

let tryLoadGameFrom (path: string) (legacyPath: string) : (GameState * GameState list) option =
    let readFile path =
        try Some (File.ReadAllText(path))
        with
        | :? FileNotFoundException
        | :? DirectoryNotFoundException -> None

    match readFile path with
    | Some json -> deserializeSession json
    | None -> readFile legacyPath |> Option.bind deserializeSession

let saveGame (state: GameState) (history: GameState list) : unit =
    saveGameAt (savePath ()) state history

let tryLoadGame () : (GameState * GameState list) option =
    let legacyPath = Path.Combine(AppContext.BaseDirectory, "Data", saveFileName)
    tryLoadGameFrom (savePath ()) legacyPath
