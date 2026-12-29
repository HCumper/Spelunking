(* Defines the effects the hosts can play or display. *)
module Spelunk.Output

open Spelunk.Model

type SoundCue =
    | UiOpen
    | UiClose
    | MoveStep
    | AttackHit
    | AttackKill
    | ErrorBump
    | WaitTurn
    | PlayerHurt
    | TargetLock
    | TargetReject

type OutputEvent =
    | PlaySound of SoundCue
    | SpeakText of string
    | AnimateProjectile of Position list

let modalEvents openedModal closedModal =
    [ if openedModal then
          PlaySound UiOpen
      if closedModal then
          PlaySound UiClose ]
