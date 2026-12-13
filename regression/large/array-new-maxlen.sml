(* Array.array with the largest length a 32-bit int can give.  It needs
 * more than 2G of memory, so it is not part of the regression script;
 * run it by hand on a 64-bit target.
 *)
val n = Int32.toInt (valOf Int32.maxInt)
(* A value the compiler cannot know. *)
val x = Word8.fromInt (7 + length (CommandLine.arguments ()))
val a = Word8Array.array (n, x)
val step = 4093
fun loop (i, ok) =
   let
      val ok = ok andalso Word8Array.sub (a, i) = x
   in
      if n - i <= step
         then ok
      else loop (i + step, ok)
   end
val ok =
   Word8Array.length a = n
   andalso Word8Array.sub (a, n - 1) = x
   andalso loop (0, true)
val () = print (if ok then "maxlen ok\n" else "maxlen FAIL\n")
