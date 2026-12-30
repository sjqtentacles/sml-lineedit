structure LineEdit :> LINEEDIT =
struct
  open Readline

  fun stepChar st c = step st (Char c)
  fun stepKey st k = step st k

  fun run st keys =
    let
      fun loop (st, []) acc = (st, List.rev acc)
        | loop (st, k :: ks) acc =
            let val (st', a) = step st k
            in loop (st', ks) (a :: acc) end
    in loop (st, keys) [] end

  fun feedString st s =
    run st (List.map Char (String.explode s))

  (* Split raw bytes into key events plus an incomplete trailing sequence.
     `Readline.decode` ends a CSI sequence at the first non-digit and drops
     bytes above 127, so it is only used here to map one complete unit (a
     single byte, or a sequence known to be whole) to its key.

       CSI = ESC [ then bytes 0x20-0x3F (parameters, intermediates), then one
             final byte 0x40-0x7E
       SS3 = ESC O then one byte 0x20-0x7E

     A sequence with no known meaning yields no key. One cut short by a byte
     that cannot belong to it is dropped, and that byte is read afresh. *)
  fun decodeKeys input =
    let
      val n = String.size input
      fun ord i = Char.ord (String.sub (input, i))
      fun is i c = String.sub (input, i) = c
      fun whole s = #1 (decode s)

      fun csiKeys "1;5C" = [Alt #"f"]      (* Ctrl+Right *)
        | csiKeys "1;3C" = [Alt #"f"]      (* Alt+Right  *)
        | csiKeys "1;5D" = [Alt #"b"]      (* Ctrl+Left  *)
        | csiKeys "1;3D" = [Alt #"b"]      (* Alt+Left   *)
        | csiKeys body =
            if CharVector.exists (fn c => c < #"@" andalso not (Char.isDigit c)) body
            then []
            else whole ("\027[" ^ body)

      fun go (i, acc) =
        if i >= n then (List.rev acc, "")
        else if is i #"\027" then escape (i, i + 1, acc)
        else if ord i >= 128 then go (i + 1, Char (String.sub (input, i)) :: acc)
        else go (i + 1, List.revAppend (whole (String.str (String.sub (input, i))), acc))

      and stop (start, acc) = (List.rev acc, String.extract (input, start, NONE))

      (* `start` is the first ESC of the sequence, `i` the byte after an ESC *)
      and escape (start, i, acc) =
        if i >= n then stop (start, acc)
        else if is i #"[" then csi (start, i + 1, i + 1, acc)
        else if is i #"O" then ss3 (start, i + 1, acc)
        else if is i #"\027" then
          (* ESC ESC [ and ESC ESC O: Meta or a lone Escape before a sequence *)
          if i + 1 >= n then stop (start, acc)
          else if is (i + 1) #"[" orelse is (i + 1) #"O"
          then escape (start, i + 1, acc)
          else go (i + 1, Alt #"\027" :: acc)
        else if ord i >= 128 then go (i, acc)  (* keep a UTF-8 character whole *)
        else go (i + 1, Alt (String.sub (input, i)) :: acc)

      and csi (start, from, i, acc) =
        if i >= n then stop (start, acc)
        else if ord i >= 0x20 andalso ord i <= 0x3F then csi (start, from, i + 1, acc)
        else if ord i >= 0x40 andalso ord i <= 0x7E then
          go (i + 1,
              List.revAppend
                (csiKeys (String.substring (input, from, i + 1 - from)), acc))
        else go (i, acc)

      and ss3 (start, i, acc) =
        if i >= n then stop (start, acc)
        else if ord i >= 0x20 andalso ord i <= 0x7E then
          go (i + 1,
              List.revAppend (whole ("\027O" ^ String.str (String.sub (input, i))), acc))
        else go (i, acc)
    in
      go (0, [])
    end

  fun feedBytes st bytes =
    let
      val (keys, pending) = decodeKeys bytes
      val (st', actions) = run st keys
    in {state = st', actions = actions, pending = pending} end

  fun previewLine st = #text (render st)
  fun previewCursor st = #cursor (render st)

  fun submitOf (Submit s) = SOME s
    | submitOf _ = NONE
  fun isSubmit (Submit _) = true
    | isSubmit _ = false
  fun isCancel Cancel = true
    | isCancel _ = false
  fun isEof Eof = true
    | isEof _ = false

  fun runUntilSubmit st keys =
    let
      fun loop (st, []) = (NONE, st)
        | loop (st, k :: ks) =
            let val (st', a) = step st k
            in case a of
                   Submit line => (SOME line, st')
                 | Cancel => (NONE, st')
                 | Eof => (NONE, st')
                 | _ => loop (st', ks)
            end
    in loop (st, keys) end
end
