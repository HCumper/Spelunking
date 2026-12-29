# Spelunk

Doctor Who-themed dungeon crawler built in F# with SadConsole, with the game logic split into a shared core for desktop and web hosts.

## Solution Structure

- `Spelunking.Core`
  - Shared game model, rules, simulation, visibility, save serialization, input intents, and data loading.
- `Spelunking.Desktop`
  - Current SadConsole/MonoGame desktop app.
- `Spelunking.Web`
  - Static Bolero WebAssembly client shell that references the shared core.
- `Spelunking.Tests`
  - xUnit/FsUnit regression tests against the shared core.

## Current Game

- Procedurally generated scrolling dungeon
- Fog of war with explored-memory tiles
- Melee and ranged combat
- Weighted monster spawning by world
- Time shifter that rewinds up to 10 turns
- JSON save/load

## Controls

- `WASD`, arrow keys, or numpad `1-9`: move
- `Space` or numpad `5`: wait
- `L`: look
- `F`: target/fire
- `I`: inventory
- `T`: time shifter
- `F5`: save
- `F9`: load
- `Q`: quit on the desktop, or start a new game in the browser
- Run: hold `.` and press a numpad direction on the desktop, or hold a movement key in the browser

On Windows, desktop saves are stored at `%LOCALAPPDATA%\Spelunking\savegame.json`. `F9` checks the old `Data/savegame.json` beside the application when the per-user save is absent. The web version saves in the browser's local storage.

## Reproducing a run

The sidebar shows the run seed. Add `?seed=42` to the web URL, or start the desktop game with `dotnet run --project Spelunking.Desktop -- --seed 42`. With the same game build and data, a seed reproduces the rooms, TARDIS and monster spawns in each world. Saves and rewind snapshots carry the seed.

## Rules Summary

- Movement is grid-based. The player can move in 8 directions.
- Moving into a monster performs a melee attack instead of movement.
- Monsters move in eight directions. They pursue the player within their configured sight radius and with a clear line of sight. A monster that loses sight of the player walks to where it last saw them, then stops. Ranged monsters fire along the eight grid directions when aligned with the player.
- Look mode is directional. Choose a direction and it reports the first visible non-floor thing on that line. If nothing is visible, it reports that.
- In target mode, choose a direction to fire the equipped ranged weapon. Shots require a direction and a target point within range.
- Bumping a wall or firing an empty weapon does not use a turn.
- Vision is limited by line of sight and the configured sight radius. Walls block sight. Previously seen tiles remain explored.
- Living players recover up to `10 HP` every `20` turns. After the final death, `F9` loads a saved game. In the browser, **New Game** starts a new run.
- Killing a monster heals the player for half of that monster's `MaxHp`, rounded up.

## Combat

- Melee and ranged attacks use the equipped weapon's `Damage`, with a minimum of `1` damage per hit.
- There is currently no armor, dodge, resistance, or damage randomness.
- A monster's toughness is mostly its `MaxHp`.

## Speed

- Speed is an action-rate stat, not tiles-per-turn movement.
- Each monster gains energy equal to its `Speed` each player turn.
- A monster spends `100` energy to move, attack in melee, or fire.
- `Speed 100` gives a monster enough energy to act once per player turn.
- A higher speed can produce multiple actions per turn. Slower monsters act when they accumulate enough energy.
- `Speed 0` means the monster never acts unless given stored energy.

## Compared With Moria

- This game is currently simpler and more deterministic than classic Moria.
- Spelunk uses fixed weapon damage in melee and at range. Moria has more attack modifiers, equipment interactions, and randomness.
- Spelunk's monsters move directly toward the player when they can see them. Moria gives creatures a wider range of behaviors.
- Monster toughness here is mostly just `MaxHp`; Moria creatures are differentiated more by combat tables, abilities, and defenses.
- Spelunk spends `100` energy per monster action. Moria also uses speed to determine turn order.
- This game currently gives passive healing and kill-based healing; that is more forgiving and gamey than Moria's more traditional recovery model.

## Data Files

- App/runtime settings: [`Spelunking.Desktop/Appsettings.json`](Spelunking.Desktop/Appsettings.json)
- Monsters: [`Spelunking.Desktop/Data/Monsters.csv`](Spelunking.Desktop/Data/Monsters.csv)
- Weapons: [`Spelunking.Desktop/Data/Weapons.csv`](Spelunking.Desktop/Data/Weapons.csv)
- Architecture diagram: [`ARCHITECTURE.md`](ARCHITECTURE.md)

`Appsettings.json` and the monster and weapon CSVs are embedded in `Spelunking.Core`, which is where the web build reads them. On the desktop, the copies beside the application (`Appsettings.json` and the `Data` folder) take precedence.

`Monsters.csv` uses `GlyphCode` for each monster's SadConsole font glyph index. ASCII-compatible values such as `68` still render as familiar letters like `D`, while custom font sheets can use non-ASCII glyph cells.

Custom SadConsole `.font` files can be placed under `Spelunking.Desktop/Fonts/` and selected with `Window:TileFontPath` in `Appsettings.json`, for example `"Fonts/MyTiles.font"`. Monster `GlyphCode` values then refer to cells in that selected tile font, while UI text continues to use SadConsole's built-in text font.

`Window:TextFontSize` controls UI text size and `Window:TileFontSize` controls the map tile size. Keeping text at `Two` and tiles at `One` shows more of the dungeon while preserving readable sidebar text.
