[<AutoOpen>]
module AutoOpen

open Hedgehog.FSharp


type InvokeTester<'a, 'b>(f: 'a -> 'b) =
  let mutable count = 0
  let mutable values = []
  let wrapped a =
    count <- count + 1
    values <- values @ [a]
    f a
  member __.Fn = wrapped
  member __.Count = count
  member __.Values = values
  member __.Reset () =
    count <- 0
    values <- []


type InvokeTester2<'a, 'b, 'c>(f: 'a -> 'b -> 'c) =
  let mutable count = 0
  let mutable values = []
  let wrapped a b =
    count <- count + 1
    values <- values @ [a, b]
    f a b
  member __.Fn = wrapped
  member __.Count = count
  member __.Values = values
  member __.Reset () =
    count <- 0
    values <- []


type InvokeTester3<'a, 'b, 'c, 'd>(f: 'a -> 'b -> 'c -> 'd) =
  let mutable count = 0
  let mutable values = []
  let wrapped a b c =
    count <- count + 1
    values <- values @ [a, b, c]
    f a b c
  member __.Fn = wrapped
  member __.Count = count
  member __.Values = values
  member __.Reset () =
    count <- 0
    values <- []


/// The bytes the current thread allocates while the action runs.
/// The action runs once before the measured run, so that the JIT and static caches do not count.
/// A garbage collection follows it, because it drops the caches that are held weakly, such as those of reflection:
/// an application collects all the time, so what is measured must not rely on them.
let allocatedBytes (action: unit -> unit) =
  action ()
  System.GC.Collect ()
  let before = System.GC.GetAllocatedBytesForCurrentThread ()
  action ()
  System.GC.GetAllocatedBytesForCurrentThread () - before


[<RequireQualifiedAccess>]
module Gen =

  let notEqualTo other g = g |> Gen.filter ((<>) other)


[<RequireQualifiedAccess>]
module String =

  let length (s: string) = s.Length


[<RequireQualifiedAccess>]
module List =

  let swap i j =
    List.permute
      (function
        | a when a = i -> j
        | a when a = j -> i
        | a -> a)

  let insert i a ma =
    (ma |> List.take i)
    @ [ a ]
    @ (ma |> List.skip i)

  let replace i a ma =
    (ma |> List.take i)
    @ [ a ]
    @ (ma |> List.skip (i + 1))
