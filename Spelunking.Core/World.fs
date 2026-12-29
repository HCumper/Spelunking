(* Converts generated dungeon layouts into map tiles and places the TARDIS. *)
module Spelunk.World

open System
open Spelunk.Config
open Spelunk.Dungeon
open Spelunk.Model

let roomCenter (room: Room) =
    { X = room.Left + room.Width / 2
      Y = room.Top + room.Height / 2 }

let pointInRoom (room: Room) point =
    point.X >= room.Left
    && point.X < room.Left + room.Width
    && point.Y >= room.Top
    && point.Y < room.Top + room.Height

let private fallbackFloorPoint (layout: Layout) =
    seq {
        for y in 0 .. layout.Height - 1 do
            for x in 0 .. layout.Width - 1 do
                if layout.Floors[y, x] then
                    yield { X = x; Y = y }
    }
    |> Seq.tryHead
    |> Option.defaultValue { X = 1; Y = 1 }

let private randomFloorPoint (random: Random) (layout: Layout) =
    let candidates =
        [| for y in 0 .. layout.Height - 1 do
               for x in 0 .. layout.Width - 1 do
                   if layout.Floors[y, x] then
                       yield { X = x; Y = y } |]

    match candidates with
    | [||] -> fallbackFloorPoint layout
    | points -> points[random.Next(points.Length)]

let createDungeon random =
    let layout: Layout = generate random (dungeonConfig ())
    let tiles = Array2D.create layout.Height layout.Width Wall

    // The generator exposes only a floor mask; world creation turns those cells into concrete tiles.
    for y in 0 .. layout.Height - 1 do
        for x in 0 .. layout.Width - 1 do
            if layout.Floors[y, x] then
                tiles[y, x] <- Floor

    let tardisPoint =
        randomFloorPoint random layout

    tiles[tardisPoint.Y, tardisPoint.X] <- Tardis

    { Width = layout.Width
      Height = layout.Height
      Tiles = tiles },
    layout.Rooms
