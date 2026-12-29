(* Tests for sml-sequencer: Euclidean (Bjorklund) rhythms, pattern expansion to
   absolute-tick MIDI events with deterministic ordering, the drum machine
   mapping, the arbitrary-event sequencer, and deterministic .mid bytes.
   Reference rhythms are the canonical Bjorklund results. *)

structure Tests =
struct
  open Harness
  structure Q = Sequencer

  fun evStr (delta, ev) =
    let val (status, data) = Q.eventStatusData ev
    in Int.toString delta ^ " " ^ Int.toString status
       ^ " [" ^ String.concatWith "," (List.map Int.toString data) ^ "]" end

  fun noteOnTicks pairs =
    List.mapPartial (fn (t, Midi.NoteOn _) => SOME t | _ => NONE)
                    (List.map (fn (t, ev) => (t, ev)) pairs)

  fun runAll () =
    let
      val () = section "Euclidean rhythms (Bjorklund)"
      val () = checkString "E(3,8) = x..x..x." ("x..x..x.", Q.euclidString (Q.euclidean 3 8))
      val () = checkString "E(5,8) = x.xx.xx." ("x.xx.xx.", Q.euclidString (Q.euclidean 5 8))
      val () = checkString "E(2,5) = x.x.." ("x.x..", Q.euclidString (Q.euclidean 2 5))
      val () = checkString "E(4,16) four-on-floor"
                 ("x...x...x...x...", Q.euclidString (Q.euclidean 4 16))
      val () = checkString "E(0,4) = ...." ("....", Q.euclidString (Q.euclidean 0 4))
      val () = checkString "E(4,4) = xxxx" ("xxxx", Q.euclidString (Q.euclidean 4 4))
      val () = checkString "E(5,4) clamps = xxxx" ("xxxx", Q.euclidString (Q.euclidean 5 4))
      val () = checkBool "E(3,8) bool list"
                 (true, Q.euclidean 3 8 = [true,false,false,true,false,false,true,false])
      val () = checkIntList "onsetIndices E(3,8) = [0,3,6]" ([0,3,6], Q.onsetIndices (Q.euclidean 3 8))

      val () = section "rotate"
      val () = checkIntList "rotate 1 [0,1,2,3]" ([1,2,3,0], Q.rotate 1 [0,1,2,3])
      val () = checkIntList "rotate -1 [0,1,2,3]" ([3,0,1,2], Q.rotate ~1 [0,1,2,3])
      val () = checkIntList "rotate 4 (= identity)" ([0,1,2,3], Q.rotate 4 [0,1,2,3])
      val () = checkString "rotate euclid E(3,8) by 1"
                 ("..x..x.x", Q.euclidString (Q.rotate 1 (Q.euclidean 3 8)))

      val () = section "GM drum map"
      val () = checkInt "kick = 36" (36, Q.kick)
      val () = checkInt "snare = 38" (38, Q.snare)
      val () = checkInt "closed hat = 42" (42, Q.closedHat)
      val () = checkInt "open hat = 46" (46, Q.openHat)
      val () = checkInt "drum channel = 9 (MIDI ch 10)" (9, Q.drumChannel)
      val () = checkString "drumName 36" ("kick", Q.drumName Q.kick)
      val () = checkString "drumName 38" ("snare", Q.drumName Q.snare)
      val () = checkString "drumName unknown" ("note60", Q.drumName 60)

      val () = section "step / track construction"
      val () = checkBool "euclidSteps marks onsets"
                 (true, Q.euclidSteps 100 3 8
                        = [SOME 100, NONE, NONE, SOME 100, NONE, NONE, SOME 100, NONE])
      val kt = Q.drumTrack Q.kick (Q.boolsToSteps 110 [true,false,true,false])
      val () = checkInt "drumTrack channel" (9, #chan kt)
      val () = checkInt "drumTrack note" (36, #note kt)
      val () = checkString "drumTrack name" ("kick", #name kt)

      val () = section "timing"
      val pat4 = { stepsPerBeat = 1, steps = 4,
                   tracks = [ Q.drumTrack Q.kick (Q.boolsToSteps 100 [true,true,true,true]) ] }
      val r1 = { tempo = 120, ppq = 480, loops = 1 }
      val () = checkInt "ticksPerStep (ppq 480, 1/beat) = 480" (480, Q.ticksPerStep 480 pat4)
      val () = checkInt "patternBeats = 4" (4, Q.patternBeats pat4)
      val pat16 = { stepsPerBeat = 4, steps = 16, tracks = [] }
      val () = checkInt "ticksPerStep sixteenths = 120" (120, Q.ticksPerStep 480 pat16)
      val () = checkInt "patternBeats 16 steps = 4" (4, Q.patternBeats pat16)

      val () = section "pattern expansion: 4-on-the-floor kick"
      val () = checkIntList "kick note-on ticks = [0,480,960,1440]"
                 ([0,480,960,1440], noteOnTicks (Q.absEvents r1 pat4))
      val () = checkInt "event count (4 hits => 8 events)" (8, Q.eventCount r1 pat4)

      val () = section "two-track interleaving order"
      val pat2 = { stepsPerBeat = 1, steps = 2,
                   tracks = [ Q.drumTrack Q.kick (Q.boolsToSteps 100 [true,false]),
                              Q.drumTrack Q.closedHat (Q.boolsToSteps 90 [true,true]) ] }
      val () = checkStringList "merged delta events (tick,chan,note ordering)"
                 ([ "0 153 [36,100]",   (* On  kick  @0   *)
                    "0 153 [42,90]",    (* On  hat   @0   *)
                    "480 137 [36,0]",   (* Off kick  @480 *)
                    "0 137 [42,0]",     (* Off hat   @480 *)
                    "0 153 [42,90]",    (* On  hat   @480 *)
                    "480 137 [42,0]" ], (* Off hat   @960 *)
                  List.map evStr (Q.patternTrack r1 pat2))
      val () = checkInt "two-track event count = 6" (6, Q.eventCount r1 pat2)

      val () = section "loops"
      val () = checkIntList "2 loops of 4-step kick"
                 ([0,480,960,1440,1920,2400,2880,3360],
                  noteOnTicks (Q.absEvents { tempo = 120, ppq = 480, loops = 2 } pat4))

      val () = section "melodic pitchTrack via sml-music"
      val bass = Q.pitchTrack "bass" 0 (valOf (Music.parseNote "C2"))
                              (Q.boolsToSteps 100 [true,false,true,false])
      val () = checkInt "C2 -> MIDI 36" (36, #note bass)
      val () = checkInt "bass channel 0" (0, #chan bass)

      val () = section "arbitrary timed-event sequencer"
      val evs = [ { tick = 480, ev = Midi.NoteOff { chan=0, note=60, vel=0 } },
                  { tick = 0,   ev = Midi.NoteOn  { chan=0, note=60, vel=80 } },
                  { tick = 480, ev = Midi.NoteOn  { chan=0, note=62, vel=80 } } ]
      val () = checkStringList "stable sort by tick, then deltas"
                 ([ "0 144 [60,80]", "480 128 [60,0]", "0 144 [62,80]" ],
                  List.map evStr (Q.renderEvents evs))

      val () = section "MIDI file bytes deterministic"
      val song = { stepsPerBeat = 4, steps = 16,
                   tracks = [ Q.drumTrack Q.kick      (Q.euclidSteps 110 4 16),
                              Q.drumTrack Q.snare     (Q.boolsToSteps 100
                                 [false,false,false,false,true,false,false,false,
                                  false,false,false,false,true,false,false,false]),
                              Q.drumTrack Q.closedHat (Q.boolsToSteps 80
                                 [true,false,true,false,true,false,true,false,
                                  true,false,true,false,true,false,true,false]) ] }
      val rsong = { tempo = 120, ppq = 480, loops = 1 }
      val bytes = Q.toBytes rsong song
      val () = checkBool "starts with MThd" (true, String.isPrefix "MThd" bytes)
      val () = checkInt "format-1, 2 tracks" (2, Midi.ntracks (Midi.parse bytes))
      val () = checkInt "byte length" (189, String.size bytes)
      val () = checkString "checksum" ("27735356", LargeInt.toString (Q.checksum bytes))

      val () = section "equal ticks keep their input order"
      fun at t ev = { tick = t, ev = ev } : Q.timedEvent
      val () = checkStringList "controller, program, note"
                 ([ "0 176 [7,100]", "0 192 [5]", "0 144 [60,80]", "10 128 [60,0]" ],
                  List.map evStr
                    (Q.renderEvents
                       [ at 0 (Midi.ControlChange { chan=0, ctrl=7, value=100 }),
                         at 0 (Midi.ProgramChange { chan=0, program=5 }),
                         at 0 (Midi.NoteOn { chan=0, note=60, vel=80 }),
                         at 10 (Midi.NoteOff { chan=0, note=60, vel=0 }) ]))
      val () = checkIntList "seven equal ticks"
                 ([1,2,3,4,5,6,7],
                  List.map (fn (_, ev) => hd (#2 (Q.eventStatusData ev)))
                    (Q.renderEvents
                       (List.map (fn n => at 5 (Midi.ProgramChange { chan=0, program=n }))
                                 [1,2,3,4,5,6,7])))

      val () = section "step ticks and pattern length"
      fun one (spb, steps, cells) =
        { stepsPerBeat = spb, steps = steps,
          tracks = [ { name = "t", chan = 0, note = 60, steps = cells } ] }
      fun looped n = { tempo = 120, ppq = 480, loops = n }
      val () = checkIntList "7 steps per beat: second loop starts on the beat"
                 ([0,480], noteOnTicks (Q.absEvents (looped 2) (one (7, 7, [SOME 100]))))
      val () = checkIntList "7 steps per beat: no gaps between steps"
                 ([0,68,68,137,137,205,205,274,274,342,342,411,411,480],
                  List.map #1 (Q.absEvents (looped 1)
                                 (one (7, 7, List.tabulate (7, fn _ => SOME 100)))))
      val () = checkIntList "cells past `steps` are ignored"
                 ([0,960], noteOnTicks (Q.absEvents (looped 2) (one (1, 2, [SOME 100, NONE, SOME 100]))))
      val () = checkIntList "missing cells are silent"
                 ([0,1440], noteOnTicks (Q.absEvents (looped 2) (one (1, 3, [SOME 100]))))

      val () = section "the track is as long as the pattern"
      fun endTick render pat =
        case #tracks (Q.toSmf render pat) of
            [_, music] => List.foldl (fn ((delta, _), t) => t + delta) 0 music
          | _ => ~1
      val () = checkInt "rests after the last note" (1920, endTick (looped 1) (one (1, 4, [SOME 100])))
      val () = checkInt "a note in the last step" (960, endTick (looped 1) (one (1, 2, [NONE, SOME 100])))
      val () = checkInt "three loops" (5760, endTick (looped 3) (one (1, 4, [SOME 100])))
      val () = checkInt "silent pattern" (1920, endTick (looped 1) (one (1, 4, [])))
      val () = checkInt "no loops" (0, endTick (looped 0) (one (1, 4, [SOME 100])))
      val () = checkInt "7 steps per beat" (480, endTick (looped 1) (one (7, 7, [SOME 100])))
      val () = checkBool "EndOfTrack is still last" (true,
                 case #tracks (Q.toSmf (looped 1) (one (1, 4, [SOME 100]))) of
                     [_, music] => (case List.last music of
                                        (1440, Midi.Meta Midi.EndOfTrack) => true | _ => false)
                   | _ => false)

      val () = section "validation"
      val () = checkInt "longest silence" (268435455, endTick { tempo = 120, ppq = 1, loops = 1 } (one (1, 268435455, [])))
      val () = check "longer silence"
                 ((ignore (Q.toSmf { tempo = 120, ppq = 1, loops = 1 } (one (1, 268435456, []))); false)
                  handle Q.Invalid _ => true | _ => false)
      val () = check "silence past the 32-bit range"
                 ((ignore (Q.toSmf { tempo = 120, ppq = 480, loops = 2000000000 } { stepsPerBeat = 1, steps = 2000000000, tracks = [] }); false)
                  handle Q.Invalid _ => true | _ => false)
      fun invalid name thunk =
        check name ((ignore (thunk ()); false) handle Q.Invalid _ => true | _ => false)
      val good = one (1, 1, [SOME 100])
      fun render (tempo, ppq, loops) () =
        Q.toBytes { tempo = tempo, ppq = ppq, loops = loops } good
      fun note (chan, n, vel) () =
        Q.absEvents r1 { stepsPerBeat = 1, steps = 1,
                         tracks = [ { name = "t", chan = chan, note = n, steps = [SOME vel] } ] }
      val () = invalid "tempo 0" (render (0, 480, 1))
      val () = invalid "tempo 3 overflows 24 bits" (render (3, 480, 1))
      val () = checkInt "tempo 4 is the slowest"
                 (15000000,
                  case #tracks (Q.toSmf { tempo = 4, ppq = 480, loops = 1 } good) of
                      (_ :: _ :: (_, Midi.Meta (Midi.SetTempo us)) :: _) :: _ => us
                    | _ => 0)
      val () = invalid "ppq 0" (render (120, 0, 1))
      val () = invalid "ppq 32768" (render (120, 32768, 1))
      val () = invalid "negative loops" (render (120, 480, ~1))
      val () = checkInt "zero loops" (0, Q.eventCount (looped 0) good)
      val () = invalid "stepsPerBeat 0" (fn () => Q.absEvents r1 (one (0, 1, [SOME 100])))
      val () = invalid "negative steps" (fn () => Q.absEvents r1 (one (1, ~1, [])))
      val () = invalid "channel 16" (note (16, 60, 100))
      val () = invalid "negative channel" (note (~1, 60, 100))
      val () = invalid "note 128" (note (0, 128, 100))
      val () = invalid "velocity 128" (note (0, 60, 128))
      val () = checkInt "highest channel, note and velocity"
                 (2, List.length (note (15, 127, 127) ()))
      val () = invalid "negative tick"
                 (fn () => Q.renderEvents [ at ~5 (Midi.ProgramChange { chan=0, program=1 }) ])

      val () = section "eventStatusData: system events"
      val () = checkString "SysEx" ("0 240 []", evStr (0, Midi.SysEx "\001\247"))
      val () = checkString "SysExEscape" ("0 247 []", evStr (0, Midi.SysExEscape "\001\247"))
    in
      Harness.run ()
    end

  val run = runAll
end
