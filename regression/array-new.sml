(* Array.array (n, x) must set every element to x.  Check sizes around
 * the lengths where an implementation may switch strategy (store loop,
 * copies, runtime fill) for several element types.
 *)
fun all n sub x eq =
   let fun go i = i >= n orelse (eq (sub i, x) andalso go (i + 1))
   in go 0 end

fun check name b = print (name ^ (if b then " ok\n" else " FAIL\n"))

val sizes = [0, 1, 2, 31, 32, 33, 63, 64, 65, 100, 1023, 1024, 1025, 100003]

val () =
   List.app
   (fn n =>
    let
       val s = Int.toString n
       val a = Word8Array.array (n, 0w7)
       val b = Array.array (n, (n, "s", 0w3: Word16.word))
       val c = Array.array (n, ())
       val r = ref 3
       val d = Array.array (n, r)
       val e = Array.array (n, SOME [n])
       val f = Word64Array.array (n, 0wxDEADBEEFCAFE)
       val g = Vector.tabulate (n, fn _ => Array.array (n mod 5, n))
    in
       check ("word8 " ^ s)
       (Word8Array.length a = n
        andalso all n (fn i => Word8Array.sub (a, i)) 0w7 op =)
       ; check ("tuple " ^ s)
         (Array.length b = n
          andalso all n (fn i => Array.sub (b, i)) (n, "s", 0w3) op =)
       ; check ("unit " ^ s) (Array.length c = n)
       ; check ("ref " ^ s) (all n (fn i => Array.sub (d, i)) r op =)
       ; check ("option " ^ s)
         (all n (fn i => Array.sub (e, i)) (SOME [n]) op =)
       ; check ("word64 " ^ s)
         (all n (fn i => Word64Array.sub (f, i)) 0wxDEADBEEFCAFE op =)
       ; check ("nested " ^ s)
         (Vector.all (fn a => Array.all (fn x => x = n) a) g)
    end)
   sizes

val () = check "negative size" ((ignore (Array.array (~1, 0)); false)
                                handle Size => true)

(* Element representations of every size, with values whose bytes are all
 * equal and values whose bytes differ, at short lengths and around the
 * element counts where an implementation may switch strategy.
 *)
val lens = [0, 1, 2, 3, 4, 5, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65,
            127, 128, 129, 170, 171, 255, 256, 257, 511, 512, 513, 1000,
            1023, 1024, 1025, 2047, 2048, 2049, 4097, 10001]

fun checkAll name (mk: int -> 'b -> 'a, sub: 'a * int -> 'b, len: 'a -> int)
             (xs: 'b list) (eq: 'b * 'b -> bool) =
   let
      fun one (n, x) =
         let val a = mk n x
         in len a = n andalso all n (fn i => sub (a, i)) x eq
            orelse (print (name ^ " length " ^ Int.toString n ^ " wrong\n")
                    ; false)
         end
   in
      check name
      (List.all (fn x => List.all (fn n => one (n, x)) lens) xs)
   end

fun arr n x = Array.array (n, x)
fun mono (array, sub, length) = (fn n => fn x => array (n, x), sub, length)
val poly = (arr, Array.sub, Array.length)

val () = checkAll "word8" (mono (Word8Array.array, Word8Array.sub, Word8Array.length))
                  [0w0, 0w1, 0wxFF] op =
val () = checkAll "word16" (mono (Word16Array.array, Word16Array.sub, Word16Array.length))
                  [0w0, 0wx0101, 0wxFFFF, 0wx1234] op =
val () = checkAll "word32" (mono (Word32Array.array, Word32Array.sub, Word32Array.length))
                  [0w0, 0wx01010101, 0wxFFFFFFFF, 0wx12345678, 0wx01] op =
val () = checkAll "word64" (mono (Word64Array.array, Word64Array.sub, Word64Array.length))
                  [0w0, 0wx0101010101010101, 0wxFFFFFFFFFFFFFFFF,
                   0wx123456789ABCDEF0, 0wx0101] op =
val () = checkAll "int64" (mono (Int64Array.array, Int64Array.sub, Int64Array.length))
                  [0, ~1, 1, ~1234567890123] op =
val () = checkAll "int" poly [0, ~1, 1, valOf Int.maxInt] op =
val () = checkAll "real32" (mono (Real32Array.array, Real32Array.sub, Real32Array.length))
                  [0.0, ~0.0, 1.5, ~3.25e10]
                  (fn (x, y) => Real32.== (x, y)
                                andalso Real32.signBit x = Real32.signBit y)
val () = checkAll "real64" (mono (RealArray.array, RealArray.sub, RealArray.length))
                  [0.0, ~0.0, 1.5, ~3.25e100]
                  (fn (x, y) => Real.== (x, y)
                                andalso Real.signBit x = Real.signBit y)
val () = checkAll "intinf" poly
                  [0, ~1, 12345,
                   IntInf.pow (3, 200), ~ (IntInf.pow (7, 99))] op =
val () = checkAll "bool" poly [false, true] op =
val () = checkAll "char" (mono (CharArray.array, CharArray.sub, CharArray.length))
                  [#"\000", #"a", #"\255"] op =
val () = checkAll "unit" poly [()] op =
val () = checkAll "string" poly ["", "abc"] op =
val () = checkAll "tuple w8 w16" poly
                  [(0w0: Word8.word, 0w0: Word16.word), (0w1, 0wx0101),
                   (0w3, 0wxBEEF)] op =
val () = checkAll "tuple w8 w64 w8" poly
                  [(0w0: Word8.word, 0w0: Word64.word, 0w0: Word8.word),
                   (0w1, 0wx0101010101010101, 0w1), (0w9, 0wx1234, 0w200)] op =
val () = checkAll "tuple w64 w64" poly
                  [(0w0: Word64.word, 0w0: Word64.word), (0w5, 0w6)] op =
val () = checkAll "tuple w32 real string w8" poly
                  [(0w7: Word32.word, 2.5, "x", 0w1: Word8.word),
                   (0w0, 0.0, "", 0w0)]
                  (fn ((a, b, c, d), (a', b', c', d')) =>
                   a = a' andalso Real.== (b, b') andalso c = c' andalso d = d')
val () = checkAll "tuple string intinf" poly
                  [("a", IntInf.pow (2, 100)), ("", 0)] op =
datatype d = A | B of int | C of string * Word8.word
val () = checkAll "datatype" poly [A, B 0, B ~1, C ("c", 0w3)] op =
val () = checkAll "option" poly [NONE, SOME 0, SOME 42] op =
val () = checkAll "vector" poly
                  [Vector.fromList [], Vector.fromList [1, 2, 3]] op =
val () = checkAll "list" poly [[], [1, 2]] op =
val () = checkAll "word8 vector" poly
                  [Word8Vector.fromList [0w1, 0w2]] op =

val () =
   let
      val k = valOf (Int.fromString "17")
      val fs = [fn y => y + k, fn y => y * k, fn _ => 0]
   in
      checkAll "function" poly fs
      (fn (f, g) => f 3 = g 3 andalso f ~5 = g ~5)
   end

(* All elements share the one value: a ref stays one ref. *)
val () =
   let
      val r = ref 0
      val a = Array.array (1000, r)
      val () = Array.sub (a, 999) := 5
   in
      check "shared ref"
      (Array.all (fn r' => r' = r andalso !r' = 5) a)
   end

(* Large arrays of pointers filled with young objects, then collections
 * in between: every element must still point to the one object.
 *)
val () =
   let
      fun mk i = (ref i, Int.toString i, (i, IntInf.pow (2, 70 + i)),
                  Array.array (3, i))
      fun ok ((r, s, (i, b), a), j) =
         !r = j andalso s = Int.toString j andalso i = j
         andalso b = IntInf.pow (2, 70 + j)
         andalso Array.all (fn x => x = j) a
      val n = 300000
      val arrs = List.tabulate (4, fn j => Array.array (n, mk j))
      val () = MLton.GC.collect ()
      val young = List.tabulate (4, fn j => mk (j + 10))
      val () = List.app (fn (a, x) => Array.update (a, 0, x))
               (ListPair.zip (arrs, young))
      val arrs' = List.map (fn a => Array.array (n, Array.sub (a, 0))) arrs
      val _ = List.tabulate (100000, fn i => ref i)
      val () = MLton.GC.collect ()
      val () = List.app (fn a => #1 (Array.sub (a, n - 1)) := 0) arrs'
      val () = List.app (fn ((r, _, _, _), j) => r := !r + j)
               (ListPair.zip (young, [10, 11, 12, 13]))
      fun allOk (a, j) = Array.all (fn x => ok (x, j)) a
   in
      check "gc"
      (List.all allOk (ListPair.zip (arrs', [10, 11, 12, 13])))
   end
