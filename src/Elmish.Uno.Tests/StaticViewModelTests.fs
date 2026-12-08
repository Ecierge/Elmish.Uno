module Elmish.Uno.Tests.StaticViewModelTests

open System
open System.Collections.Concurrent
open System.Collections.ObjectModel
open System.Collections.Specialized
open System.ComponentModel
open System.Windows.Input

open Hedgehog
open Hedgehog.FSharp
open Hedgehog.Xunit
open Swensen.Unquote

open Elmish.Uno

type internal TestVm<'model, 'msg, 'B1 when 'model : not null and 'msg : not null>(model, binding: Binding<'model,'msg>) as this =
  inherit ViewModelBase<'model, 'msg>({ initialModel = model; dispatch = (fun x -> this.Dispatch x); loggingArgs = LoggingViewModelArgs.none })

  let pcTriggers = ConcurrentDictionary<string, int>()
  let ecTriggers = ConcurrentDictionary<string, int>()
  let ccTriggers = ConcurrentDictionary<string, NotifyCollectionChangedEventArgs list>()
  let cecTriggers = ConcurrentDictionary<string, int>()
  let dispatchMsgs = ResizeArray<'msg> ()


  do
    (this :> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
      pcTriggers.AddOrUpdate(e.PropertyName |> nonNull, 1, (fun _ count -> count + 1)) |> ignore
    )

    (this :> INotifyDataErrorInfo).ErrorsChanged.Add (fun e ->
      ecTriggers.AddOrUpdate(e.PropertyName |> nonNull, 1, (fun _ count -> count + 1)) |> ignore
    )

  member _.UpdateModel(m) = IViewModel.updateModel(this, m)

  static member GetPropertyName = nameof(Unchecked.defaultof<TestVm<'model, 'msg, 'B1>>.GetProperty)
  member _.GetProperty = base.Get<'B1>(binding |> Binding.unboxT)

  member private __.Dispatch x =
    dispatchMsgs.Add x

  member __.NumPcTriggersFor propName =
    pcTriggers.TryGetValue propName |> snd

  member __.NumEcTriggersFor propName =
    ecTriggers.TryGetValue propName |> snd

  member __.NumCcTriggersFor propName =
    ccTriggers.GetOrAdd(propName, []).Length

  member __.NumCecTriggersFor propName =
    cecTriggers.TryGetValue propName |> snd

  member __.Dispatches =
    dispatchMsgs |> Seq.toList

  member __.CcTriggersFor propName =
    ccTriggers.TryGetValue propName |> snd |> Seq.toList

  /// Starts tracking CollectionChanged triggers for the specified prop.
  /// Will cause the property to be retrieved.
  member this.TrackCcTriggersForGetProperty () =
    (this.GetProperty |> unbox<INotifyCollectionChanged>).CollectionChanged.Add
      (fun e ->
        ccTriggers.AddOrUpdate(
          TestVm<'model, 'msg, 'B1>.GetPropertyName,
          [e],
          (fun _ me -> e :: me)) |> ignore
      )

  /// Starts tracking CanExecuteChanged triggers for the specified prop.
  /// Will cause the property to be retrieved.
  member this.TrackCecTriggersForGetProperty () =
    (this.GetProperty |> unbox<ICommand>).CanExecuteChanged.Add
      (fun _ ->
        cecTriggers.AddOrUpdate(TestVm<'model, 'msg, 'B1>.GetPropertyName, 1, (fun _ count -> count + 1)) |> ignore
      )

module TestVm =

    let GetPropertyName<'model, 'msg, 'B1 when 'model : not null and 'msg : not null> =
        TestVm<'model, 'msg, 'B1>.GetPropertyName

[<AutoOpen>]
module Helpers =


  let internal oneWay x = x |> Binding.oneWay
  let internal oneWayLazy x = x |> Func3.curry Binding.oneWayLazy
  let internal oneWaySeqLazy x = x |> Func5.curry Binding.oneWaySeqLazy
  let internal twoWay x = x |> Func2.curry Binding.twoWay
  let internal twoWayValidate
      name
      (get: 'model -> 'a)
      (set: 'a -> 'model -> 'msg)
      (validate: 'model -> string voption) =
    Binding.twoWayValidate (get, set, validate) name


  let internal cmd x = x |> Binding.Cmd.create



  let internal cmdParam
      name
      (exec: 'a -> 'model -> 'msg voption)
      (canExec: 'a -> 'model -> bool) =
    ({ Exec = unbox >> exec
       CanExec = unbox >> canExec }
     |> CmdData
     |> BaseBindingData
     |> createBinding) name


  let internal subModel
      name
      (getModel: 'model -> 'subModel voption)
      (toMsg: 'subMsg -> 'msg)
      (bindings: Binding<'subModel, 'subMsg> list)
      (sticky: bool) =
    Binding.subModelOpt(getModel, snd, toMsg, bindings, sticky) name


  let internal subModelSeq
      name
      (getModels: 'model -> 'subModel list)
      (getId: 'subModel -> 'id)
      (toMsg: 'id * 'subMsg -> 'msg)
      (bindings: Binding<'subModel, 'subMsg> list) =
    name
    |> Binding.subModelSeq (bindings = bindings, getId = getId)
    |> Binding.mapModel (fun m -> getModels m)
    |> Binding.mapMsg toMsg



  let internal subModelSelectedItem
      name
      subModelSeqBindingName
      (get: 'model -> 'id voption)
      (set: 'id voption -> 'model -> 'msg) =
    Binding.subModelSelectedItem (subModelSeqBindingName, get, set) name


/// <summary>
/// A static view model whose property leaves the name of its binding to the compiler,
/// as <see cref="System.Runtime.CompilerServices.CallerMemberNameAttribute"/> does it.
/// </summary>
type internal CallerNamedVm(model: int, dispatch: int -> unit) =
  inherit ViewModelBase<int, int>({ initialModel = model; dispatch = dispatch; loggingArgs = LoggingViewModelArgs.none })

  member vm.Number
    with get () : int = vm.Get() Binding.TwoWayT.id<int>
    and set (value: int) = vm.Set(value) Binding.TwoWayT.id<int>

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)


module CallerMemberName =


  /// <summary>The getter passes no name, so its binding has the name of the property.</summary>
  [<Property>]
  let ``when Get is called without a name, must bind the name of the calling property`` (m1: int) (m2: int) =
    let vm = CallerNamedVm(m1, ignore)
    let changed = ResizeArray<string | null>()
    (vm :> INotifyPropertyChanged).PropertyChanged.Add (fun e -> changed.Add e.PropertyName)

    test <@ vm.Number = m1 @>

    vm.UpdateModel m2

    test <@ vm.Number = m2 @>
    test <@ changed |> Seq.contains (nameof vm.Number) @>


  /// <summary>The setter passes no name either.</summary>
  [<Property>]
  let ``when Set is called without a name, must dispatch the value`` (m: int) (value: int) =
    let dispatched = ResizeArray<int>()
    let vm = CallerNamedVm(m, dispatched.Add)

    vm.Number <- value

    test <@ List.ofSeq dispatched = [ value ] @>


module OneWay =


  [<Property>]
  let ``when retrieved, should always return the value returned by get`` (m1: int) (m2: int) =
    let get = string<int>

    let binding = oneWay get TestVm.GetPropertyName
    let vm = TestVm(m1, binding)

    test <@ vm.GetProperty = get m1 @>

    vm.UpdateModel m2

    test <@ vm.GetProperty = get m2 @>


  [<Property>]
  let ``when model is updated, should trigger PC once iff the return value of get changes`` (m1: int) (m2: int) =
    let get = string<int>

    let binding = oneWay get TestVm.GetPropertyName
    let vm = TestVm(m1, binding)
    let _ = vm.GetProperty

    vm.UpdateModel m2
    test <@ vm.NumPcTriggersFor TestVm.GetPropertyName = if get m1 = get m2 then 0 else 1 @>

  [<Property>]
  let ``on model increment, sticky-to-even binding returns even number`` (m: int) =
    let isEven x = x % 2 = 0

    let returnEven a =
      function
      | b when isEven b -> b
      | _ -> a

    let binding = (oneWay id >> Binding.addSticky isEven) TestVm.GetPropertyName
    let vm = TestVm(m, binding)
    // Binding must be triggered first to memoize the value
    let _ = vm.GetProperty

    vm.UpdateModel (m + 1)
    test <@ vm.GetProperty = returnEven m (m + 1) @>

module OneWayLazy =


  [<Property>]
  let ``when retrieved initially, should return the value returned by map`` (m: int) =
    let get = string<int>
    let equals = (=)
    let map = String.length

    let binding = oneWayLazy get equals map TestVm.GetPropertyName
    let vm = TestVm(m, binding)

    test <@ vm.GetProperty = (m |> get |> map) @>


  [<Property>]
  let ``when retrieved after update and equals returns false, should return the value returned by map`` (m1: int) (m2: int) =
    let get = string<int>
    let equals _ _ = false
    let map = String.length

    let binding = oneWayLazy get equals map TestVm.GetPropertyName
    let vm = TestVm(m1, binding)
    vm.UpdateModel m2

    test <@ vm.GetProperty = (m2 |> get |> map) @>


  [<Property>]
  let ``when retrieved after update and equals returns true, should return the previous value returned by map``
      (m1: int) (m2: int) =
    let get = string<int>
    let equals _ _ = true
    let map = String.length

    let binding = oneWayLazy get equals map TestVm.GetPropertyName
    let vm = TestVm(m1, binding)
    let _ = vm.GetProperty  // populate cache
    vm.UpdateModel m2

    test <@ vm.GetProperty = (m1 |> get |> map) @>


  [<Property>]
  let ``when retrieved, updated, and retrieved again, should call map once after the update iff equals returns false``
      (m1: int) (m2: int) (eq: bool) =
    let get = string
    let equals _ _ = eq
    let map = InvokeTester String.length

    let binding = oneWayLazy get equals map.Fn TestVm.GetPropertyName
    let vm = TestVm(m1, binding)

    let _ = vm.GetProperty
    vm.UpdateModel m2
    map.Reset ()
    let _ = vm.GetProperty

    test <@ map.Count = if eq then 0 else 1 @>


  [<Property>]
  let ``map should never be called during model update`` (m1: int) (m2: int) =
    let get = string
    let equals = (=)
    let map = InvokeTester String.length

    let binding = oneWayLazy get equals map.Fn TestVm.GetPropertyName
    let vm = TestVm(m1, binding)
    let _ = vm.GetProperty

    test <@ map.Count = 1 @>

    vm.UpdateModel m2

    test <@ map.Count = 1 @>


  [<Property>]
  let ``when retrieved several times between updates, map is called at most once`` (m1: int) (m2: int) =
    let get = string
    let equals = (=)
    let map = InvokeTester String.length

    let binding = oneWayLazy get equals map.Fn TestVm.GetPropertyName
    let vm = TestVm(m1, binding)

    let _ = vm.GetProperty
    let _ = vm.GetProperty
    test <@ map.Count <= 1 @>

    map.Reset ()
    vm.UpdateModel m2
    let _ = vm.GetProperty
    let _ = vm.GetProperty
    test <@ map.Count <= 1 @>


  [<Property>]
  let ``when model is updated, should trigger PC once iff equals is false`` (m1: int) (m2: int) (eq: bool) =
    let get = string
    let equals _ _ = eq
    let map = String.length

    let binding = oneWayLazy get equals map TestVm.GetPropertyName
    let vm = TestVm(m1, binding)
    let _ = vm.GetProperty
    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor TestVm.GetPropertyName = if not eq then 1 else 0 @>
