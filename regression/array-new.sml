(* Array.array (n, x) fills a prefix element by element and doubles it with
 * Array_copyArray; check that every element is x for sizes around the
 * prefix length and the doubling boundaries, for several element types.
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
