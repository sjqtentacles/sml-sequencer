(* sequencer.sml - step / event sequencer + drum machine over sml-midi.

   Patterns expand to absolute-tick note-on/off events with a fully
   deterministic ordering, then to a delta-time sml-midi track and a complete
   format-1 Standard MIDI File (conductor track + one merged music track). *)

structure Sequencer :> SEQUENCER =
struct

  (* ---------------- Euclidean rhythm (Bjorklund) ---------------- *)
  fun euclidean k n =
    if n <= 0 then []
    else if k <= 0 then List.tabulate (n, fn _ => false)
    else if k >= n then List.tabulate (n, fn _ => true)
    else
      let
        fun take' (xs, m) = List.take (xs, m)
        fun drop' (xs, m) = List.drop (xs, m)
        fun zipApp (a, b) = ListPair.map (fn (x, y) => x @ y) (a, b)
        fun loop (a, b) =
          if List.length b <= 1 then a @ b
          else
            let
              val la = List.length a
              val lb = List.length b
              val m = Int.min (la, lb)
              val newA = zipApp (take' (a, m), take' (b, m))
              val newB = if la > lb then drop' (a, m) else drop' (b, m)
            in
              loop (newA, newB)
            end
        val a0 = List.tabulate (k, fn _ => [true])
        val b0 = List.tabulate (n - k, fn _ => [false])
      in
        List.concat (loop (a0, b0))
      end

  fun euclidString bs =
    String.implode (List.map (fn b => if b then #"x" else #".") bs)

  fun onsetIndices bs =
    let
      fun go (_, []) = []
        | go (i, b :: rest) = if b then i :: go (i + 1, rest) else go (i + 1, rest)
    in go (0, bs) end

  fun rotate n xs =
    let
      val len = List.length xs
    in
      if len = 0 then xs
      else
        let val k = ((n mod len) + len) mod len
        in List.drop (xs, k) @ List.take (xs, k) end
    end

  (* ---------------- GM percussion ---------------- *)
  val drumChannel = 9
  val sideStick = 37
  val kick = 36
  val snare = 38
  val clap = 39
  val closedHat = 42
  val pedalHat = 44
  val openHat = 46
  val lowTom = 45
  val midTom = 47
  val highTom = 50
  val crash = 49
  val ride = 51

  fun drumName n =
    case n of
        35 => "acoustic-bass-drum"
      | 36 => "kick"
      | 37 => "side-stick"
      | 38 => "snare"
      | 39 => "clap"
      | 40 => "electric-snare"
      | 42 => "closed-hat"
      | 44 => "pedal-hat"
      | 45 => "low-tom"
      | 46 => "open-hat"
      | 47 => "mid-tom"
      | 49 => "crash"
      | 50 => "high-tom"
      | 51 => "ride"
      | _ => "note" ^ Int.toString n

  (* ---------------- pattern model ---------------- *)
  type step = int option
  type track = { name : string, chan : int, note : int, steps : step list }
  type pattern = { stepsPerBeat : int, steps : int, tracks : track list }

  fun hit v = SOME v
  val off = NONE
  fun boolsToSteps v bs = List.map (fn b => if b then SOME v else NONE) bs
  fun euclidSteps v k n = boolsToSteps v (euclidean k n)

  fun drumTrack note steps =
    { name = drumName note, chan = drumChannel, note = note, steps = steps }

  fun pitchTrack name chan p steps =
    { name = name, chan = chan, note = Music.toMidi p, steps = steps }

  (* ---------------- timing ---------------- *)
  fun ticksPerStep ppq ({ stepsPerBeat, ... } : pattern) = ppq div stepsPerBeat
  fun patternBeats ({ stepsPerBeat, steps, ... } : pattern) = steps div stepsPerBeat

  (* ---------------- rendering ---------------- *)
  type render = { tempo : int, ppq : int, loops : int }

  exception Invalid of string

  fun validate ({ tempo, ppq, loops } : render) ({ stepsPerBeat, steps, tracks } : pattern) =
    let
      fun need (what, lo, hi) n =
        if n >= lo andalso n <= hi then ()
        else raise Invalid (what ^ " out of range: " ^ Int.toString n)
      fun atLeast (what, lo) n =
        if n >= lo then () else raise Invalid (what ^ " out of range: " ^ Int.toString n)
      fun checkTrack ({ chan, note, steps = ss, ... } : track) =
        ( need ("channel", 0, 15) chan
        ; need ("note", 0, 127) note
        ; List.app (fn SOME vel => need ("velocity", 0, 127) vel | NONE => ()) ss )
    in
      (* the tempo is stored as 60000000 div tempo in 24 bits *)
      need ("tempo", 4, 60000000) tempo;
      need ("ppq", 1, 32767) ppq;
      atLeast ("loops", 0) loops;
      atLeast ("stepsPerBeat", 1) stepsPerBeat;
      atLeast ("steps", 0) steps;
      List.app checkTrack tracks
    end

  (* timed raw event; kind 0 = off (sorts first at equal key), 1 = on *)
  type raw = { tick : int, chan : int, note : int, kind : int, ev : Midi.event }

  (* Tick at which step `i` (counted from the start of the first loop) begins.
     Scaling before dividing keeps steps from drifting when stepsPerBeat does
     not divide ppq. *)
  fun stepTick (ppq, stepsPerBeat) i =
    Int.fromLarge (Int.toLarge i * Int.toLarge ppq div Int.toLarge stepsPerBeat)

  fun trackRaws (tickOf, steps, loops) ({ chan, note, steps = ss, ... } : track) =
    let
      fun stepRaws (i, s) =
        case s of
            NONE => []
          | SOME vel =>
              [ { tick = tickOf i, chan = chan, note = note, kind = 1,
                  ev = Midi.NoteOn { chan = chan, note = note, vel = vel } },
                { tick = tickOf (i + 1), chan = chan, note = note, kind = 0,
                  ev = Midi.NoteOff { chan = chan, note = note, vel = 0 } } ]
      (* the pattern's length rules: extra cells are ignored, missing ones
         are silent *)
      val cells = if List.length ss > steps then List.take (ss, steps) else ss
      fun loopRaws l =
        let
          fun go (_, []) = []
            | go (i, s :: rest) = stepRaws (i, s) :: go (i + 1, rest)
        in List.concat (go (l * steps, cells)) end
    in
      List.concat (List.tabulate (loops, loopRaws))
    end

  fun rawCmp (a : raw, b : raw) =
    case Int.compare (#tick a, #tick b) of
        EQUAL =>
          (case Int.compare (#chan a, #chan b) of
               EQUAL =>
                 (case Int.compare (#note a, #note b) of
                      EQUAL => Int.compare (#kind a, #kind b)  (* off (0) before on (1) *)
                    | o3 => o3)
             | o2 => o2)
      | o1 => o1

  fun mergeSort cmp xs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (x :: xs, y :: ys) =
            (case cmp (x, y) of GREATER => y :: merge (x :: xs, ys)
                              | _ => x :: merge (xs, y :: ys))
      (* contiguous halves, so that equal keys keep their input order *)
      fun split xs =
        let val half = List.length xs div 2
        in (List.take (xs, half), List.drop (xs, half)) end
    in
      case xs of [] => [] | [x] => [x]
        | _ => let val (a, b) = split xs in merge (mergeSort cmp a, mergeSort cmp b) end
    end

  fun absEvents (render as { ppq, loops, ... } : render)
                (pat as { stepsPerBeat, steps, tracks } : pattern) =
    let
      val () = validate render pat
      val tickOf = stepTick (ppq, stepsPerBeat)
      val raws = List.concat (List.map (trackRaws (tickOf, steps, loops)) tracks)
      val sorted = mergeSort rawCmp raws
    in
      List.map (fn r => (#tick r, #ev r)) sorted
    end

  fun toDeltas pairs =
    let fun go (_, []) = []
          | go (prev, (tick, ev) :: rest) = (tick - prev, ev) :: go (tick, rest)
    in go (0, pairs) end

  fun patternTrack render pat = toDeltas (absEvents render pat)

  fun eventCount render pat = List.length (absEvents render pat)

  (* ---------------- arbitrary timed-event sequencer ---------------- *)
  type timedEvent = { tick : int, ev : Midi.event }

  fun renderEvents evs =
    let
      val () =
        List.app (fn { tick, ... } : timedEvent =>
                    if tick >= 0 then ()
                    else raise Invalid ("negative tick: " ^ Int.toString tick)) evs
      fun cmp (a : timedEvent, b : timedEvent) = Int.compare (#tick a, #tick b)
      val sorted = mergeSort cmp evs
    in
      toDeltas (List.map (fn e => (#tick e, #ev e)) sorted)
    end

  (* ---------------- whole-file output ---------------- *)
  fun conductorTrack ({ tempo, ... } : render) =
    [ (0, Midi.Meta (Midi.TrackName "Sequencer")),
      (0, Midi.Meta (Midi.TimeSignature { num = 4, den = 4, clocks = 24, notes32 = 8 })),
      (0, Midi.Meta (Midi.SetTempo (60000000 div tempo))),
      (0, Midi.Meta Midi.EndOfTrack) ]

  fun toSmf (render : render) pat =
    let
      val events = absEvents render pat
      val lastTick = List.foldl (fn ((tick, _), _) => tick) 0 events
      (* The track lasts as long as the pattern, trailing silence included.
         LargeInt: a long silence can pass the range of a 32-bit int. *)
      val { ppq, loops, ... } = render
      val endTick = Int.toLarge loops * Int.toLarge (#steps pat) * Int.toLarge ppq
                    div Int.toLarge (#stepsPerBeat pat)
      val rest = endTick - Int.toLarge lastTick
      val () = if rest <= 268435455 then ()
               else raise Invalid "silence at the end is longer than a MIDI delta time"
      val music = toDeltas events
        @ [ (Int.fromLarge rest, Midi.Meta Midi.EndOfTrack) ]
      val music = (0, Midi.Meta (Midi.TrackName "Pattern")) :: music
    in
      { format = 1, division = #ppq render,
        tracks = [ conductorTrack render, music ] }
    end

  fun toBytes render pat = Midi.write (toSmf render pat)

  (* ---------------- inspection ---------------- *)
  fun eventStatusData ev =
    case ev of
        Midi.NoteOff { chan, note, vel } => (0x80 + chan, [note, vel])
      | Midi.NoteOn { chan, note, vel } => (0x90 + chan, [note, vel])
      | Midi.KeyPressure { chan, note, pressure } => (0xA0 + chan, [note, pressure])
      | Midi.ControlChange { chan, ctrl, value } => (0xB0 + chan, [ctrl, value])
      | Midi.ProgramChange { chan, program } => (0xC0 + chan, [program])
      | Midi.ChannelPressure { chan, pressure } => (0xD0 + chan, [pressure])
      | Midi.PitchBend { chan, value } => (0xE0 + chan, [value mod 128, value div 128])
      | Midi.SysEx _ => (0xF0, [])
      | Midi.SysExEscape _ => (0xF7, [])
      | Midi.Meta _ => (0xFF, [])

  fun checksum s =
    let
      val n = String.size s
      fun go (i, a, b) =
        if i >= n then (a, b)
        else
          let val a' = (a + Char.ord (String.sub (s, i))) mod 65521
              val b' = (b + a') mod 65521
          in go (i + 1, a', b') end
      val (a, b) = go (0, 1, 0)
    in
      LargeInt.fromInt b * 65536 + LargeInt.fromInt a
    end

end
