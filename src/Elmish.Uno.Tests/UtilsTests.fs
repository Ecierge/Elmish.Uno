module Elmish.Uno.Tests.UtilsTests

open Xunit
open Hedgehog
open Hedgehog.FSharp
open Hedgehog.Xunit
open Swensen.Unquote

open Elmish.Uno


module refEq =


  [<Property>]
  let ``returns true if the arguments are referentially equal`` () =
    property {
      let! x = Gen.auto<int * string>
      let y = x
      test <@ refEq x y = true @>
    }


  [<Property>]
  let ``returns true if the arguments are not referentially equal`` () =
    property {
      let! x = Gen.auto<int * string>
      let! y = Gen.auto<int * string>
      test <@ refEq x y = false @>
    }



module elmEq =


  type TestObj = { X: int }


  module Tuples =


    [<Property(1000<tests>)>]
    let ``returns false if any non-string reference type member is not referentially equal``
        (x1: int) (y1: int) (x2: string) (y2: string) (x3: TestObj) (y3: TestObj) =
      test <@ elmEq (x1, x2, x3) (y1, y2, y3) = false @>


    [<Property(1000<tests>)>]
    let ``returns false if all non-string reference type members are referentially equal and all string and value type members are structurally equal``
        (x1: int) (y1: int) (x2: string) (y2: string) (x3: TestObj) =
      let y3 = x3
      test <@ elmEq (x1, x2, x3) (y1, y2, y3) = (x1 = y1 && x2 = y2) @>


  module Records =


    type TestValues = { i: int; s: string; t: TestObj }


    [<Property(1000<tests>)>]
    let ``returns false if any non-string reference type member is not referentially equal`` (t1: TestValues) (t2: TestValues) =
      test <@ elmEq t1 t2 = false @>


    [<Property(1000<tests>)>]
    let ``returns false if all non-string reference type members are referentially equal and all string and value type members are structurally equal``
        (t1: TestValues) (t2: TestValues) =
      let t2 = { t2 with t = t1.t }
      test <@ elmEq t1 t2 = (t1.i = t2.i && t1.s = t2.s) @>


module ValueOption =

  open System

  module toNull =

    let testNonNull expected =
      test <@ Ok expected = (expected |> ValueSome |> ValueOption.toNull) @>

    [<Property>]
    let ``toNull returns contents of ValueSome when given ValueSome`` (o: obj) (s: string) (i: int) (b: bool) =
      testNonNull o
      testNonNull s
      testNonNull i
      testNonNull b

    let testNullForNullable<'a when 'a : equality> () =
      test <@ Ok Unchecked.defaultof<'a> = ValueOption.toNull<'a> ValueNone @>

    [<Fact>]
    let ``toNull returns null when given ValueNone for nullable type`` () =
      testNullForNullable<obj> ()
      testNullForNullable<string> ()
      testNullForNullable<Nullable<int>> ()
      testNullForNullable<Nullable<bool>> ()

    let testNullForNonNullable<'a when 'a : equality> () =
      let expected = typeof<'a>.Name |> ValueOption.ToNullError.ValueCannotBeNull |> Error
      test <@ expected = ValueOption.toNull<'a> ValueNone @>

    [<Fact>]
    let ``toNull returns ValueCannotBeNull Error when given ValueNone for non-nullable type`` () =
      testNullForNonNullable<int> ()
      testNullForNonNullable<bool> ()

    type Foo = { Foo: unit }
    type Bar = Bar of unit

    [<Fact>]
    let ``toNull does not throw NullReferenceException given reference type`` () =
      ValueOption.toNull<Foo> ValueNone |> ignore
      ValueOption.toNull<Bar> ValueNone |> ignore

  module ofNull =

    let testNull<'a when 'a : equality> () =
      let input = Unchecked.defaultof<'a>
      test <@ ValueNone = ValueOption.ofNull input @>

    [<Fact>]
    let ``ofNull returns ValueNone when input is null`` () =
      testNull<obj> ()
      testNull<string> ()
      testNull<Nullable<int>> ()

    let testNonNull input =
      test <@ ValueSome input = ValueOption.ofNull input @>

    [<Property>]
    let ``ofNull returns ValueSome of input when input is nonnull`` (o: obj) (s: string) (i: int) =
      testNonNull o
      testNonNull s
      testNonNull i
