(* Provides desktop implementations of the core effect boundaries. *)
module Spelunk.DesktopServices

open System
open System.Buffers.Binary
open System.Speech.Synthesis
open Microsoft.Xna.Framework.Audio
open Spelunk.Config
open Spelunk.Model
open Spelunk.Output
open Spelunk.Services

let private createSpeechService () =
    let settings = speechSettings ()

    if not settings.Enabled then
        fun (_: string) -> ()
    else
        try
            let synthesizer = new SpeechSynthesizer()
            synthesizer.SetOutputToDefaultAudioDevice()
            synthesizer.Rate <- max -10 (min 10 settings.Rate)
            synthesizer.Volume <- max 0 (min 100 settings.Volume)

            fun text ->
                if not (String.IsNullOrWhiteSpace text) then
                    synthesizer.SpeakAsyncCancelAll()
                    synthesizer.SpeakAsync(text) |> ignore
        with ex ->
            Console.Error.WriteLine($"Speech disabled: {ex.Message}")
            fun (_: string) -> ()

let liveServices : Services =
    { SaveGame = fun (state, history) -> Spelunk.Save.saveGame state history
      TryLoadGame = Spelunk.Save.tryLoadGame
      Speak = createSpeechService () }

let private createCombatSound frequency duration =
    let sampleRate = 22050
    let sampleCount = int (duration * float sampleRate)
    let pcm = Array.zeroCreate<byte> (sampleCount * 2)

    for index in 0 .. sampleCount - 1 do
        let time = float index / float sampleRate
        let progress = time / duration
        let envelope = min 1.0 (time / 0.004) * (1.0 - progress) ** 2.0
        let phase = 2.0 * Math.PI * frequency * time * (1.0 - 0.3 * progress)
        let sample = int16 (32767.0 * 0.13 * envelope * sin phase)
        BinaryPrimitives.WriteInt16LittleEndian(pcm.AsSpan(index * 2, 2), sample)

    new SoundEffect(pcm, sampleRate, AudioChannels.Mono)

type CombatAudio() =
    let hit = lazy (createCombatSound 270.0 0.075)
    let kill = lazy (createCombatSound 160.0 0.13)
    let mutable available = true

    member _.Play cue =
        try
            match cue with
            | AttackHit when available -> hit.Value.Play() |> ignore
            | AttackKill when available -> kill.Value.Play() |> ignore
            | _ -> ()
        with :? NoAudioHardwareException ->
            available <- false

    interface IDisposable with
        member _.Dispose() =
            if hit.IsValueCreated then hit.Value.Dispose()
            if kill.IsValueCreated then kill.Value.Dispose()
