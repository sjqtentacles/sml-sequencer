(* sequencer.sig

   A step / event sequencer and drum machine in pure Standard ML, producing
   sml-midi events and Standard MIDI Files. Built on sml-midi (event model +
   SMF writer) and sml-music (pitch -> MIDI note mapping for melodic tracks).

   A `pattern` is a grid of steps over one or more tracks. Each track names a
   MIDI channel and a single note (a pitch or a GM percussion note); each step
   is `NONE` (silent) or `SOME vel` (a hit at that velocity). The pattern's
   resolution is `stepsPerBeat` (e.g. 4 = sixteenth notes) and it has a fixed
   `steps` count. Expanding a pattern over a tempo, PPQ and a number of loops
   yields an absolute-tick, deterministically ordered list of note-on/off
   events, then a delta-time track and a `.mid` byte string.

   No FFI, threads, clock or randomness: identical inputs always produce
   identical outputs (and byte-identical .mid files) under MLton and Poly/ML. *)

signature SEQUENCER =
sig
  (* ---- Euclidean rhythms (Bjorklund) ---- *)
  (* euclidean k n: spread k onsets as evenly as possible over n steps.
     E(3,8) = [true,false,false,true,false,false,true,false]. *)
  val euclidean    : int -> int -> bool list
  val euclidString : bool list -> string        (* 'x' for onset, '.' for rest *)
  val onsetIndices : bool list -> int list      (* indices where true *)
  val rotate       : int -> 'a list -> 'a list  (* left-rotate by n (mod len) *)

  (* ---- GM percussion (channel 10 = index 9) ---- *)
  val drumChannel : int
  val kick : int  val snare : int  val closedHat : int  val openHat : int
  val pedalHat : int  val crash : int  val ride : int  val clap : int
  val lowTom : int  val midTom : int  val highTom : int  val sideStick : int
  val drumName : int -> string                  (* GM name, else "note<n>" *)

  (* ---- pattern model ---- *)
  type step = int option                        (* NONE = off, SOME vel = hit *)
  type track = { name : string, chan : int, note : int, steps : step list }
  type pattern = { stepsPerBeat : int, steps : int, tracks : track list }

  (* step / track construction *)
  val hit         : int -> step                 (* SOME vel *)
  val off         : step                        (* NONE *)
  val boolsToSteps : int -> bool list -> step list      (* vel -> bools -> steps *)
  val euclidSteps  : int -> int -> int -> step list     (* vel -> k -> n -> steps *)
  val drumTrack    : int -> step list -> track          (* drumNote -> steps -> track *)
  val pitchTrack   : string -> int -> Music.pitch -> step list -> track

  (* ---- timing ---- *)
  val ticksPerStep : int -> pattern -> int      (* ppq div stepsPerBeat *)
  val patternBeats : pattern -> int             (* steps / stepsPerBeat (floor) *)

  (* ---- rendering ---- *)
  type render = { tempo : int, ppq : int, loops : int }

  (* Raised by the rendering functions below, instead of writing wrong bytes. *)
  exception Invalid of string

  (* Raises Invalid unless tempo is 4..60000000, ppq 1..32767, loops >= 0,
     stepsPerBeat >= 1, steps >= 0, and every track has chan 0..15, note
     0..127 and velocities 0..127. *)
  val validate : render -> pattern -> unit

  (* Step i starts at tick i * ppq div stepsPerBeat and lasts until the next
     step. Each loop plays exactly `steps` cells of every track: extra cells
     are ignored and missing ones are silent. *)

  (* merged, absolute-tick note-on/off events for all tracks, stably ordered by
     (tick, channel, note) with note-offs before note-ons at a shared key. *)
  val absEvents    : render -> pattern -> (int * Midi.event) list
  val patternTrack : render -> pattern -> Midi.track
  val eventCount   : render -> pattern -> int

  (* ---- arbitrary timed-event sequencer ---- *)
  type timedEvent = { tick : int, ev : Midi.event }
  val renderEvents : timedEvent list -> Midi.track   (* stable sort by tick, deltas;
                                                        Invalid if a tick < 0 *)

  (* ---- whole-file output ---- *)
  (* The music track ends where the pattern does, at tick
     loops * steps * ppq div stepsPerBeat, so a rest at the end is kept.
     Invalid if that rest is over 268435455 ticks. *)
  val toSmf   : render -> pattern -> Midi.smf
  val toBytes : render -> pattern -> string

  (* ---- inspection ---- *)
  val eventStatusData : Midi.event -> int * int list
  val checksum        : string -> LargeInt.int       (* Adler-32 *)
end
