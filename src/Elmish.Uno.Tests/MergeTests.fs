module Elmish.Uno.Tests.MergeTests

open System
open System.Collections.ObjectModel
open System.Collections.Specialized

open Xunit
open Hedgehog
open Hedgehog.FSharp
open Hedgehog.Xunit
open Swensen.Unquote

open Elmish.Uno


let getIdAsId = id
let createAsId a _ = a
let updateNoOp _ _ _ = ()
let internal merge x = x |> Merge.keyed


let private trackCC (observableCollection: ObservableCollection<_>) =
  let collection = Collection<_> ()
  observableCollection.CollectionChanged.Add collection.Add
  collection

let private testObservableCollectionContainsDataInArray observableCollection array =
  let actual = observableCollection |> Seq.toList
  let expected = array |> Array.toList
  test <@ expected = actual @>


[<Property>]
let ``starting from empty, when items merged, should contain those items and call create exactly once for each item and never call update``
    (array: Guid array) =
  let observableCollection = ObservableCollection<_> ()
  let createTracker = InvokeTester2 createAsId
  let updateTracker = InvokeTester3 updateNoOp

  merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array

  testObservableCollectionContainsDataInArray observableCollection array
  test <@ createTracker.Count = array.Length @>
  test <@ updateTracker.Count = 0 @>

[<Property>]
let ``starting with random items, when merging the same items, should still contain those items and never call create and call update exactly once for each item and trigger no CC event``
    (array: Guid array) =
  let observableCollection = ObservableCollection<_> array
  let createTracker = InvokeTester2 createAsId
  let updateTracker = InvokeTester3 updateNoOp
  let ccEvents = trackCC observableCollection

  merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array

  testObservableCollectionContainsDataInArray observableCollection array
  test <@ createTracker.Count = 0 @>
  test <@ updateTracker.Count = array.Length @>
  test <@ ccEvents.Count = 0 @>


[<Property>]
let ``starting with random items, when merging random items, should contain the random items``
    (array1: Guid array) (array2: Guid array) =
  let observableCollection = ObservableCollection<_> array1

  merge getIdAsId getIdAsId createAsId updateNoOp (observableCollection |> CollectionTarget.create) array2

  testObservableCollectionContainsDataInArray observableCollection array2

[<Property>]
let ``starting with random items, when merging after an addition, should contain the merged items and call create exactly once and call update exactly once for each original item``
    (list1: Guid list) (addedItem: Guid) =
  property {
    let! list2 = list1 |> Gen.constant |> Gen.addElement addedItem

    let observableCollection = ObservableCollection<_> list1
    let array2 = list2 |> List.toArray
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 1 @>
    test <@ updateTracker.Count = array2.Length - 1 @>
  }

[<Property>]
let ``starting with random items, when merging after a removal, should contain the merged items and never call create and call update exactly once for each remaining item``
    (list2: Guid list) (removedItem: Guid) =
  property {
    let! list1 = list2 |> Gen.constant |> Gen.addElement removedItem

    let observableCollection = ObservableCollection<_> list1
    let array2 = list2 |> List.toArray
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 0 @>
    test <@ updateTracker.Count = array2.Length @>
  }

[<Property>]
let ``starting with random items, when merging after a move, should contain the merged items and never call create and call update exactly once for each item``
    (list: Guid list) (movedItem: Guid) (additionalItem: Guid) =
  property {
    let! i1 = (0, list.Length + 1) ||> Range.constant |> Gen.int32
    let! i2 = (0, list.Length + 1) ||> Range.constant |> Gen.int32 |> Gen.notEqualTo i1

    let list = additionalItem :: list
    let list1 = list |> List.insert i1 movedItem
    let array2 = list |> List.insert i2 movedItem |> List.toArray
    let observableCollection = ObservableCollection<_> list1
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 0 @>
    test <@ updateTracker.Count = array2.Length @>
  }

[<Property>]
let ``starting with random items, when merging after a replacement, should contain the merged items and call create exactly once and call update exactly once for each original item that remains``
    (list1Head: Guid) (list1Tail: Guid list) (list2Replacement: Guid) =
  property {
    let! replcementIndex = (0, list1Tail.Length) ||> Range.constant |> Gen.int32

    let list1 = list1Head :: list1Tail
    let observableCollection = ObservableCollection<_> list1
    let array2 =
      list1
      |> List.replace replcementIndex list2Replacement
      |> List.toArray
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 1 @>
    test <@ updateTracker.Count = array2.Length - 1 @>
  }

[<Property>]
let ``starting with random items, when merging after swapping two adjacent items, should contain the merged items and never call create and call update exactly once for each item`` () =
  property {
    let! list1 = Gen.guid |> Gen.list (Range.constant 2 50)
    let! firstSwapIndex = (0, list1.Length - 2) ||> Range.constant |> Gen.int32

    let observableCollection = ObservableCollection<_> list1
    let array2 =
      list1
      |> List.swap firstSwapIndex (firstSwapIndex + 1)
      |> List.toArray
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 0 @>
    test <@ updateTracker.Count = array2.Length @>
  }

[<Property>]
let ``starting with random items, when merging after swapping two items, should contain the merged items and never call create and call update exactly once for each item`` () =
  property {
    let! list1 = Gen.guid |> Gen.list (Range.constant 2 50)
    let! i = (0, list1.Length - 1) ||> Range.constant |> Gen.int32
    let! j = (0, list1.Length - 1) ||> Range.constant |> Gen.int32 |> Gen.notEqualTo i

    let observableCollection = ObservableCollection<_> list1
    let array2 =
      list1
      |> List.swap i j
      |> List.toArray
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 0 @>
    test <@ updateTracker.Count = array2.Length @>
  }

[<Property>]
let ``starting with random items, when merging after shuffling, should contain the merged items and never call create and call update eactly once for each item`` () =
  property {
    let! list1 = Gen.guid |> Gen.list (Range.constant 2 50)
    let! list2 = list1 |> Gen.shuffle |> Gen.notEqualTo list1

    let observableCollection = ObservableCollection<_> list1
    let array2 = list2 |> List.toArray
    let createTracker = InvokeTester2 createAsId
    let updateTracker = InvokeTester3 updateNoOp

    merge getIdAsId getIdAsId createTracker.Fn updateTracker.Fn (observableCollection |> CollectionTarget.create) array2

    testObservableCollectionContainsDataInArray observableCollection array2
    test <@ createTracker.Count = 0 @>
    test <@ updateTracker.Count = array2.Length @>
  }

type TestClass (id: int, data: string) =
  member _.Id = id
  member _.Data = data
  override __.GetHashCode() = 0
  override __.Equals that =
    // All instances of TestClass are considered equal.
    // Not very helpful, but a valid implementation.
    that :? TestClass

[<Property>]
let ``starting with two TestClass instances, when merging after removing the last one, should trigger CC-Remove for removed item``
    (id1: int) (data1: string) (data2: string) =
  // In test name, using "CC-Remove" instead of "CC.Remove" to avoid this bug:
  // https://developercommunity.visualstudio.com/t/test-explorer-doesnt-show-tests-correctly-when-dot/297822

  property {
    let! id2 = Gen.auto<int> |> Gen.notEqualTo id1

    let tc1 = TestClass(id1, data1)
    let tc2 = TestClass(id2, data2)
    let array1 = [| tc1; tc2 |]
    let array2 = [| tc1 |]
    let observableCollection = ObservableCollection<_> array1
    let ccEvents = trackCC observableCollection
    let getId (tc: TestClass) = tc.Id

    merge getId getId createAsId updateNoOp (observableCollection |> CollectionTarget.create) array2

    test <@
      match
        (ccEvents
        |> Seq.filter (fun e -> e.Action = NotifyCollectionChangedAction.Remove)
        |> Seq.head).OldItems
      with
      | null -> false
      | oldItems -> (oldItems.[0] |> nonNull :?> TestClass).Id = tc2.Id
    @>
  }

[<Property>]
let ``starting with two TestClass instances, when merging after updating the last one, should call update on updated item``
    (id1: int) (data1: string) (data2: string) =
  property {
    let! id2 = Gen.auto<int> |> Gen.notEqualTo id1
    let! data3 = Gen.auto<string> |> Gen.notEqualTo data2

    let tc1 = TestClass(id1, data1)
    let tc2 = TestClass(id2, data2)
    let tc3 = TestClass(id2, data3)
    let array1 = [| tc1; tc2 |]
    let array2 = [| tc1; tc3 |]
    let observableCollection = ObservableCollection<_> array1
    let getId (tc: TestClass) = tc.Id

    let mutable mTarget = None
    let update target _ _ =
      mTarget <- Some target

    merge getId getId createAsId update (observableCollection |> CollectionTarget.create) array2

    let actual = mTarget
    test <@ actual.Value.Id = tc2.Id @>
  }


/// Generates an item as a pair of an ID and a value.
/// There are few IDs and few values, so two lists often contain items with the same ID and sometimes with the same value.
let private genItem = gen {
  let! id = Gen.int32 (Range.constant 0 7)
  let! value = Gen.int32 (Range.constant 0 2)
  return id, value
}

let private genItems = genItem |> Gen.list (Range.constant 0 8) |> Gen.map (List.distinctBy fst)

type ItemsAttribute() =
  inherit GenAttribute<(int * int) list>()
  override _.Generator = genItems

[<Property>]
let ``starting with random items, when merging random items, should call update with the index at which the target item is``
    ([<Items>] list1: (int * int) list) ([<Items>] list2: (int * int) list) =
  let observableCollection = ObservableCollection<_> list1
  let calls = ResizeArray<_> ()
  let update targetItem sourceItem index =
    let isAtIndex = index >= 0 && index < observableCollection.Count && observableCollection.[index] = targetItem
    if not isAtIndex then calls.Add ((targetItem, sourceItem, index))

  merge fst fst createAsId update (observableCollection |> CollectionTarget.create) (list2 |> List.toArray)

  let misplaced = calls |> Seq.toList
  test <@ misplaced = [] @>

/// Merges as the OneWaySeq binding does: an item that differs from the target item replaces it.
let private mergeReplacing (observableCollection: ObservableCollection<int * int>) (list: (int * int) list) =
  let target = observableCollection |> CollectionTarget.create
  let update oldItem newItem index = if oldItem <> newItem then target.SetAt (index, newItem)
  merge fst fst createAsId update target (list |> List.toArray)

[<Property>]
let ``starting with random items, when merging random items with changed values, should contain the merged items``
    ([<Items>] list1: (int * int) list) ([<Items>] list2: (int * int) list) =
  let observableCollection = ObservableCollection<_> list1

  mergeReplacing observableCollection list2

  testObservableCollectionContainsDataInArray observableCollection (list2 |> List.toArray)

[<Fact>]
let ``starting with one item, when merging a changed item after an addition before it, should contain the merged items`` () =
  let observableCollection = ObservableCollection<_> [ 0, 0 ]
  let list2 = [ 1, 0; 0, 1 ]

  mergeReplacing observableCollection list2

  testObservableCollectionContainsDataInArray observableCollection (list2 |> List.toArray)

[<Fact>]
let ``starting with two items, when merging a changed item after a removal before it, should contain the merged items`` () =
  let observableCollection = ObservableCollection<_> [ 0, 0; 1, 0 ]
  let list2 = [ 1, 1 ]

  mergeReplacing observableCollection list2

  testObservableCollectionContainsDataInArray observableCollection (list2 |> List.toArray)
