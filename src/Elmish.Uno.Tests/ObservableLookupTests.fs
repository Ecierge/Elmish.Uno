module Elmish.Uno.Tests.ObservableLookupTests

open System.Collections.Generic
open System.Collections.Specialized
open System.Linq

open Xunit
open Hedgehog.Xunit
open Swensen.Unquote

open Elmish.Collections


let private keyOf (group: obj | null) = (nonNull group :?> IGrouping<int, string>).Key

/// Follows the announced changes of the groups the way a view does: it trusts the announced indexes.
let private followGroups (lookup: ObservableLookup<int, string>) =
  let shown = ResizeArray<int> lookup.Keys
  lookup.CollectionChanged.Add (fun e ->
    match e.Action with
    | NotifyCollectionChangedAction.Add -> shown.Insert (e.NewStartingIndex, keyOf (nonNull e.NewItems).[0])
    | NotifyCollectionChangedAction.Remove ->
      let key = keyOf (nonNull e.OldItems).[0]
      let shownKey = shown.[e.OldStartingIndex]
      test <@ shownKey = key @>
      shown.RemoveAt e.OldStartingIndex
    | NotifyCollectionChangedAction.Reset ->
      shown.Clear ()
      shown.AddRange lookup.Keys
    | action -> failwith $"Unexpected change {action}")
  shown

let private testShowsGroupsOf (lookup: ObservableLookup<int, string>) (shown: ResizeArray<int>) =
  let expected = lookup.Keys |> Seq.toList
  let actual = shown |> Seq.toList
  test <@ expected = actual @>


[<Property>]
let ``when elements are added one by one, every new group should be announced at its place`` (keys: int list) =
  let lookup = ObservableLookup<int, string> ()
  let shown = followGroups lookup

  for key in keys do
    lookup.Add (key, string key)

  shown |> testShowsGroupsOf lookup
  test <@ Seq.toList shown = (keys |> List.distinct |> List.sort) @>

[<Property>]
let ``when sequences of elements are added, every new group should be announced at its place`` (keys: int list) =
  let lookup = ObservableLookup<int, string> ()
  let shown = followGroups lookup

  for key in keys do
    lookup.Add (key, Seq.replicate 2 (string key))

  shown |> testShowsGroupsOf lookup

[<Property>]
let ``when groupings are added, every new group should be announced at its place`` (keys: int list) =
  let lookup = ObservableLookup<int, string> ()
  let shown = followGroups lookup

  for grouping in keys.Distinct().GroupBy (id, string) do
    lookup.Add grouping

  shown |> testShowsGroupsOf lookup

[<Property>]
let ``when groups are removed, every one should be announced at the place it had`` (keys: int list) (removed: int list) =
  let lookup = ObservableLookup<int, string> ()

  for key in Seq.append keys removed do
    lookup.Add (key, string key)

  let shown = followGroups lookup

  for key in removed do
    lookup.Remove key |> ignore

  shown |> testShowsGroupsOf lookup

[<Property>]
let ``when the groups have an order of their own, the announced places should follow it`` (keys: int list) =
  let lookup = ObservableLookup<int, string> (Comparer.Create (fun x y -> compare y x))
  let shown = followGroups lookup

  for key in keys do
    lookup.Add (key, string key)

  test <@ Seq.toList shown = (keys |> List.distinct |> List.sortDescending) @>

  for key in keys |> List.truncate (keys.Length / 2) do
    lookup.Remove key |> ignore

  shown |> testShowsGroupsOf lookup

[<Fact>]
let ``when groups are added in the order of their keys, each should be announced after the ones before it`` () =
  let lookup = ObservableLookup<string, int> ()
  let indexes = ResizeArray<int> ()
  lookup.CollectionChanged.Add (fun e -> indexes.Add e.NewStartingIndex)

  for key in [ "Common"; "Garage"; "Townhouse" ] do
    lookup.Add (key, 1)

  test <@ Seq.toList indexes = [ 0; 1; 2 ] @>
