(* demo.sml - a one-bar drum machine pattern (kick / snare / hats) plus a
   Euclidean rhythm, rendered to sml-midi events and a Standard MIDI File.
   Deterministic: identical stdout and identical assets/demo.mid bytes on every
   run and under both MLton and Poly/ML. *)

structure Q = Sequencer

fun pad w s =
  if String.size s >= w then s
  else s ^ String.implode (List.tabulate (w - String.size s, fn _ => #" "))

(* ---- Euclidean rhythms ---- *)
val () = print "Euclidean rhythms E(k,n) (Bjorklund):\n"
val () =
  List.app
    (fn (k, n) =>
       print ("  E(" ^ Int.toString k ^ "," ^ Int.toString n ^ ") = "
              ^ Q.euclidString (Q.euclidean k n) ^ "\n"))
    [ (3, 8), (5, 8), (4, 16), (7, 16) ]

(* ---- a one-bar (16-step) drum pattern ---- *)
val sixteen = 16
fun beats4 v = Q.boolsToSteps v
  [true,false,false,false, true,false,false,false,
   true,false,false,false, true,false,false,false]      (* 4-on-the-floor *)
fun backbeat v = Q.boolsToSteps v
  [false,false,false,false, true,false,false,false,
   false,false,false,false, true,false,false,false]      (* snare on 2 & 4 *)
fun eighths v = Q.boolsToSteps v
  [true,false,true,false, true,false,true,false,
   true,false,true,false, true,false,true,false]          (* closed hat 8ths *)

val pattern =
  { stepsPerBeat = 4, steps = sixteen,
    tracks = [ Q.drumTrack Q.kick      (beats4 110),
               Q.drumTrack Q.snare     (backbeat 100),
               Q.drumTrack Q.closedHat (eighths 80) ] }

val render = { tempo = 120, ppq = 480, loops = 1 }

val () = print "\nOne-bar pattern (PPQ 480, 16 sixteenth steps @ 120 BPM):\n"
val () =
  List.app
    (fn { name, note, ... } =>
       print ("  " ^ pad 12 name ^ " note=" ^ Int.toString note ^ "\n"))
    (#tracks pattern)

(* ---- absolute-tick note-on table ---- *)
val () = print "\nAbsolute-tick note-on events:\n"
val () = print ("  " ^ pad 8 "tick" ^ pad 12 "drum" ^ "vel\n")
val () =
  List.app
    (fn (tick, ev) =>
       case ev of
           Midi.NoteOn { note, vel, ... } =>
             print ("  " ^ pad 8 (Int.toString tick)
                    ^ pad 12 (Q.drumName note) ^ Int.toString vel ^ "\n")
         | _ => ())
    (Q.absEvents render pattern)

(* ---- render to a Standard MIDI File ---- *)
val bytes = Q.toBytes render pattern
val () =
  let val out = BinIO.openOut "assets/demo.mid"
  in BinIO.output (out, Byte.stringToBytes bytes); BinIO.closeOut out end
val () = print "\nWrote assets/demo.mid:\n"
val () = print ("  total events = " ^ Int.toString (Q.eventCount render pattern) ^ "\n")
val () = print ("  byte length  = " ^ Int.toString (String.size bytes) ^ "\n")
val () = print ("  adler32      = " ^ LargeInt.toString (Q.checksum bytes) ^ "\n")
