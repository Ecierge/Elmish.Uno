module Elmish.Uno.Tests.DynamicViewModelTests

open System
open System.Collections.Concurrent
open System.Collections.ObjectModel
open System.Collections.Specialized
open System.ComponentModel
open System.Windows.Input

open FSharp.Interop.Dynamic

open Xunit
open Hedgehog
open Hedgehog.FSharp
open Hedgehog.Xunit
open Swensen.Unquote

open Elmish.Uno
open Microsoft.Extensions.Logging
open Microsoft.UI.Xaml.Data


type private INotifyPropertyChanged = System.ComponentModel.INotifyPropertyChanged
type private PropertyChangedEventHandler = System.ComponentModel.PropertyChangedEventHandler
type private PropertyChangedEventArgs = System.ComponentModel.PropertyChangedEventArgs

type private INotifyDataErrorInfo = System.ComponentModel.INotifyDataErrorInfo
type private DataErrorsChangedEventArgs = System.ComponentModel.DataErrorsChangedEventArgs

[<AutoOpen>]
module Extensions =

  type DynamicViewModel<'model, 'msg when 'model : not null and 'msg : not null> with

    member internal this.Get propName =
      (?) this propName

    member internal this.Set propName value =
      (?<-) this propName value


type internal TestVm<'model, 'msg when 'model : not null and 'msg : not null>(model, bindings) as this =
  inherit DynamicViewModel<'model, 'msg>({ initialModel = model; dispatch = (fun x -> this.Dispatch x); loggingArgs = LoggingViewModelArgs.none }, bindings)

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

  new(model, binding) = TestVm(model, [binding])

  member _.UpdateModel(m) = IViewModel.updateModel(this, m)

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
  member this.TrackCcTriggersFor propName =
    try
      (this.Get propName : INotifyCollectionChanged).CollectionChanged.Add (fun e ->
        ccTriggers.AddOrUpdate(
          propName,
          [e],
          (fun _ me -> e :: me)) |> ignore
      )
    with _ ->
      (this.Get propName |> unbox<INotifyCollectionChanged>).CollectionChanged.Add (fun e ->
        ccTriggers.AddOrUpdate(
          propName,
          [e],
          (fun _ me -> e :: me)) |> ignore
      )

  /// Starts tracking CanExecuteChanged triggers for the specified prop.
  /// Will cause the property to be retrieved.
  member this.TrackCecTriggersFor propName =
    (this.Get propName : ICommand).CanExecuteChanged.Add (fun _ ->
      cecTriggers.AddOrUpdate(propName, 1, (fun _ count -> count + 1)) |> ignore
    )



[<AutoOpen>]
module Helpers =

  let identifierNameGen = Gen.alphaNum |> Gen.string (Range.exponential 1 50)

  type IdentifierNameAttribute() =
    inherit GenAttribute<string>()
    override _.Generator = identifierNameGen

  type NullableObjAttribute() =
    inherit GenAttribute<obj | null>()
    override _.Generator = Gen.auto<obj> |> Gen.withNull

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
    |> Binding.subModelSeq (getId = getId, bindings = bindings)
    |> Binding.mapModel (fun m -> getModels m)
    |> Binding.mapMsg toMsg



  let internal subModelSelectedItem
      name
      subModelSeqBindingName
      (get: 'model -> 'id voption)
      (set: 'id voption -> 'model -> 'msg) =
    Binding.subModelSelectedItem (subModelSeqBindingName, get, set) name



module OneWay =


  [<Property>]
  let ``when retrieved, should always return the value returned by get`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>

    let binding = oneWay get name
    let vm = TestVm(m1, binding)

    let dynamicProperty = (vm :> ICustomPropertyProvider).GetCustomProperty(name)

    test <@ vm.Get name = get m1 @>
    test <@ dynamicProperty.GetValue(vm) = get m1 @>

    vm.UpdateModel m2

    test <@ vm.Get name = get m2 @>
    test <@ dynamicProperty.GetValue(vm) = get m2 @>


  [<Property>]
  let ``when model is updated, should trigger PC once iff the return value of get changes``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>

    let binding = oneWay get name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2
    test <@ vm.NumPcTriggersFor name = if get m1 = get m2 then 0 else 1 @>

  [<Property>]
  let ``on model increment, sticky-to-even binding returns even number`` ([<IdentifierName>] name: string) (m: int) =
    let isEven x = x % 2 = 0

    let returnEven a =
      function
      | b when isEven b -> b
      | _ -> a

    let binding = oneWay id name |> Binding.addSticky isEven
    let vm = TestVm(m, binding)

    vm.UpdateModel (m + 1)
    test <@ vm.Get name = returnEven m (m + 1) @>

  [<Property>]
  let ``when model updated, event is not called before view model property is updated``
      ([<IdentifierName>] name: string) (m1: int) =
    property {
      let! m2 = Gen.auto<int> |> Gen.notEqualTo m1

      let get = string<int>

      let binding = oneWay get name
      let vm = TestVm(m1, binding)
      let mutable eventFired = false

      (vm :> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
        test <@ e.PropertyName = name @>
        test <@ vm.Get name = get m2 @>
        eventFired <- true
      )

      vm.UpdateModel m2

      test <@ eventFired @>
    }



module OneWayLazy =


  [<Property>]
  let ``when retrieved initially, should return the value returned by map`` ([<IdentifierName>] name: string) (m: int) =
    let get = string<int>
    let equals = (=)
    let map = String.length

    let binding = oneWayLazy get equals map name
    let vm = TestVm(m, binding)

    test <@ vm.Get name = (m |> get |> map) @>


  [<Property>]
  let ``when retrieved after update and equals returns false, should return the value returned by map``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>
    let equals _ _ = false
    let map = String.length

    let binding = oneWayLazy get equals map name
    let vm = TestVm(m1, binding)
    vm.UpdateModel m2

    test <@ vm.Get name = (m2 |> get |> map) @>


  [<Property>]
  let ``when retrieved after update and equals returns true, should return the previous value returned by map``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>
    let equals _ _ = true
    let map = String.length

    let binding = oneWayLazy get equals map name
    let vm = TestVm(m1, binding)
    vm.Get name |> ignore  // populate cache
    vm.UpdateModel m2

    test <@ vm.Get name = (m1 |> get |> map) @>


  [<Property>]
  let ``when retrieved, updated, and retrieved again, should call map once after the update iff equals returns false``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) (eq: bool) =
    let get = string
    let equals _ _ = eq
    let map = InvokeTester String.length

    let binding = oneWayLazy get equals map.Fn name
    let vm = TestVm(m1, binding)

    vm.Get name |> ignore
    vm.UpdateModel m2
    map.Reset ()
    vm.Get name |> ignore

    test <@ map.Count = if eq then 0 else 1 @>


  [<Property>]
  let ``map should never be called during model update`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string
    let equals = (=)
    let map = InvokeTester String.length

    let binding = oneWayLazy get equals map.Fn name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ map.Count = 0 @>


  [<Property>]
  let ``when retrieved several times between updates, map is called at most once``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string
    let equals = (=)
    let map = InvokeTester String.length

    let binding = oneWayLazy get equals map.Fn name
    let vm = TestVm(m1, binding)

    vm.Get name |> ignore
    vm.Get name |> ignore
    test <@ map.Count <= 1 @>

    map.Reset ()
    vm.UpdateModel m2
    vm.Get name |> ignore
    vm.Get name |> ignore
    test <@ map.Count <= 1 @>


  [<Property>]
  let ``when model is updated, should trigger PC once iff equals is false``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) (eq: bool) =
    let get = string
    let equals _ _ = eq
    let map = String.length

    let binding = oneWayLazy get equals map name
    let vm = TestVm(m1, binding)
    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor name = if not eq then 1 else 0 @>



module OneWaySeqLazy =


  let private testObservableCollectionContainsExpectedItems (vm: DynamicViewModel<_, _>) name expected =
    let actual = (vm.Get name : ObservableCollection<_>) |> Seq.toList
    test <@ expected = actual @>


  [<Property>]
  let ``when retrieved initially, should return an ObservableCollection with the values returned by map``
      ([<IdentifierName>] name: string) (m: Guid list) =
    let get = id
    let equals = (=)
    let map = id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map itemEquals getId name
    let vm = TestVm(m, binding)

    testObservableCollectionContainsExpectedItems vm name (m |> get |> map)


  [<Property>]
  let ``given equals returns false, when retrieved after update, should return an ObservableCollection with the new values returned by map``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =
    let get = id
    let equals _ _ = false
    let map = id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map itemEquals getId name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    testObservableCollectionContainsExpectedItems vm name (m2 |> get |> map)


  [<Property>]
  let ``given equals returns true, when retrieved after update, should return an ObservableCollection with the previous values returned by map``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =
    let get = id
    let equals _ _ = true
    let map = id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map itemEquals getId name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    testObservableCollectionContainsExpectedItems vm name (m1 |> get |> map)


  [<Property>]
  let ``during VM instantiation, get should be called at most once``
      ([<IdentifierName>] name: string) (m1: Guid list) (eq: bool) =
    let get = InvokeTester id
    let equals _ _ = eq
    let map = id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get.Fn equals map itemEquals getId name
    TestVm(m1, binding) |> ignore

    test <@ get.Count <= 1 @>


  [<Property>]
  let ``during VM instantiation, map should have be called at most once``
      ([<IdentifierName>] name: string) (m1: Guid list) (eq: bool) =
    let get = id
    let equals _ _ = eq
    let map = InvokeTester id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map.Fn itemEquals getId name
    TestVm(m1, binding) |> ignore

    test <@ map.Count <= 1 @>


  [<Property>]
  let ``given equals returns true, during model update, map should be called at most once``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =
    let get = id
    let equals _ _ = true
    let map = InvokeTester id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map.Fn itemEquals getId name
    let vm = TestVm(m1, binding)

    map.Reset ()
    vm.UpdateModel m2

    test <@ map.Count = 0 @>


  [<Property>]
  let ``when equals returns false, during model update, map should be called at most once``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =
    let get = id
    let equals _ _ = false
    let map = InvokeTester id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map.Fn itemEquals getId name
    let vm = TestVm(m1, binding)

    map.Reset ()
    vm.UpdateModel m2

    test <@ map.Count <= 1 @>


  [<Property>]
  let ``during model update, get should be called at most twice``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) (eq: bool) = // once on current model and once on new model
    let get = InvokeTester id
    let equals _ _ = eq
    let map = id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get.Fn equals map itemEquals getId name
    let vm = TestVm(m1, binding)

    get.Reset ()
    vm.UpdateModel m2

    test <@ get.Count <= 2 @>


  [<Property>]
  let ``when retrieved several times after VM initialization, map is called at most once``
      ([<IdentifierName>] name: string) (m1: Guid list) =
    let get = id
    let equals = (=)
    let map = InvokeTester id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map.Fn itemEquals getId name
    let vm = TestVm(m1, binding)

    vm.Get name |> ignore
    vm.Get name |> ignore

    test <@ map.Count <= 1 @>


  [<Property>]
  let ``when retrieved several times after update, map is called at most once``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =
    let get = id
    let equals = (=)
    let map = InvokeTester id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map.Fn itemEquals getId name
    let vm = TestVm(m1, binding)

    map.Reset ()
    vm.UpdateModel m2

    vm.Get name |> ignore
    vm.Get name |> ignore

    test <@ map.Count <= 1 @>


  [<Property>]
  let ``for any behavior of equals or itemEquals, when model is updated, should never trigger PC``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) (eq: bool) (itemEq: bool) =  // because this binding should only trigger CC
    let get = id
    let equals _ _ = eq
    let map = InvokeTester id
    let itemEquals _ _ = itemEq
    let getId = id

    let binding = oneWaySeqLazy get equals map.Fn itemEquals getId name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor name = 0 @>


  [<Property>]
  let ``given equals returns true, when model is updated, should never trigger CC``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =
    let get = id
    let equals _ _ = true
    let map = id
    let itemEquals = (=)
    let getId = id

    let binding = oneWaySeqLazy get equals map itemEquals getId name
    let vm = TestVm(m1, binding)

    vm.TrackCcTriggersFor name
    vm.UpdateModel m2

    test <@ vm.NumCcTriggersFor name = 0 @>


  [<Property>]
  let ``given equals returns false and itemEquals returns false, when model is updated, should contain expected items in collection``
      ([<IdentifierName>] name: string) =
    property {
      let! m1 = Gen.guid |> Gen.list (Range.constant 1 50)
      let! m2 = Gen.guid |> Gen.list (Range.constant 1 50)

      let get = id
      let equals _ _ = false
      let map = id
      let itemEquals _ _ = false
      let getId = id

      let binding = oneWaySeqLazy get equals map itemEquals getId name
      let vm = TestVm(m1, binding)

      vm.UpdateModel m2

      testObservableCollectionContainsExpectedItems vm name m2
    }



module TwoWay =


  [<Property>]
  let ``when retrieved, should always return the value returned by get`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>
    let set _ _ = ""

    let binding = twoWay get set name
    let vm = TestVm(m1, binding)

    let dynamicProperty = (vm :> ICustomPropertyProvider).GetCustomProperty(name)

    test <@ vm.Get name = get m1 @>
    test <@ dynamicProperty.GetValue(vm) = get m1 @>

    vm.UpdateModel m2

    test <@ vm.Get name = get m2 @>
    test <@ dynamicProperty.GetValue(vm) = get m2 @>


  [<Property>]
  let ``when model is updated, should trigger PC once iff the return value of get changes``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>
    let set _ _ = ""

    let binding = twoWay get set name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2
    test <@ vm.NumPcTriggersFor name = if get m1 = get m2 then 0 else 1 @>


  [<Property>]
  let ``when set, should call dispatch once with the value returned by set``
      ([<IdentifierName>] name: string) (m: int) (p: string) =
    let get = string
    let set (p: string) (m: int) = string m + p

    let binding = twoWay get set name
    let vm = TestVm(m, binding)

    vm.Set name p

    test <@ vm.Dispatches = [set p m] @>

    let dynamicProperty = (vm :> ICustomPropertyProvider).GetCustomProperty(name)
    dynamicProperty.SetValue(vm, p)
    test <@ vm.Dispatches = [set p m; set p m] @>



module TwoWayValidate =


  [<Property>]
  let ``when retrieved, should always return the value returned by get`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>
    let set _ _ = ""
    let validate _ = ValueNone

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m1, binding)

    let dynamicProperty = (vm :> ICustomPropertyProvider).GetCustomProperty(name)

    test <@ vm.Get name = get m1 @>
    test <@ dynamicProperty.GetValue(vm) = get m1 @>

    vm.UpdateModel m2

    test <@ vm.Get name = get m2 @>
    test <@ dynamicProperty.GetValue(vm) = get m2 @>


  [<Property>]
  let ``when model is updated, should trigger PC once iff the return value of get changes``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get = string<int>
    let set _ _ = ""
    let validate _ = ValueNone

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor name = if get m1 = get m2 then 0 else 1 @>


  [<Property>]
  let ``when set, should call dispatch once with the value returned by set``
      ([<IdentifierName>] name: string) (m: int) (p: string) =
    let get = string
    let set (p: string) (m: int) = string m + p
    let validate _ = ValueNone

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m, binding)

    vm.Set name p

    test <@ vm.Dispatches = [set p m] @>

    let dynamicProperty = (vm :> ICustomPropertyProvider).GetCustomProperty(name)
    dynamicProperty.SetValue(vm, p)
    test <@ vm.Dispatches = [set p m; set p m] @>


  /// The shape of a throttled two-way binding that an application adds the errors of a server to.
  [<Fact>]
  let ``when a validation is added to a validated binding, must return the errors of both validations`` () =
    let name = "Value"
    let validateFirst pair = Validity.tryError pair.First
    let validateSecond pair = Validity.errors pair.Second
    let binding =
      twoWayValidate name (fun _ -> "") (fun _ _ -> "") validateFirst
      |> Binding.alterMsgStream id
      |> Binding.addValidation validateSecond
    let vm = TestVm({ First = Invalid "inner"; Second = Valid }, binding)
    let vm' = vm :> INotifyDataErrorInfo
    let errors () = vm'.GetErrors name |> Seq.cast<string> |> Seq.toList

    test <@ vm'.HasErrors @>
    test <@ errors () = [ "inner" ] @>

    vm.UpdateModel { First = Invalid "inner"; Second = Invalid "outer" }

    test <@ errors () = [ "inner"; "outer" ] @>
    test <@ vm.NumEcTriggersFor name = 1 @>


  [<Property>]
  let ``when model is updated, should trigger ErrorsChanged iff the value returned by validate changes``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get _ = ""
    let set _ _ = ""
    let validate m = if m < 0 then ValueSome (string m) else ValueNone

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumEcTriggersFor name = if validate m1 = validate m2 then 0 else 1 @>


  [<Property>]
  let ``when model is updated, should trigger NotifyPropertyChanged on HasErrors iff the value returned by validate changes``
      (name: string) (m1: int) (m2: int) =
    let get _ = ""
    let set _ _ = ""
    let validate m = if m < 0 then ValueSome (string m) else ValueNone

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor "HasErrors" = if (validate m1 |> ValueOption.isNone) = (validate m2 |> ValueOption.isNone) then 0 else 1 @>


  [<Property>]
  let ``when validate returns ValueNone, HasErrors should return false and GetErrors should return an empty collection``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get _ = ""
    let set _ _ = ""
    let validate _ = ValueNone

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m1, binding)
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors = false @>
    test <@ vm'.GetErrors name |> Seq.cast |> Seq.isEmpty @>

    vm.UpdateModel m2

    test <@ vm'.HasErrors = false @>
    test <@ vm'.GetErrors name |> Seq.cast |> Seq.isEmpty @>


  [<Property>]
  let ``when validate returns ValueSome, HasErrors should return true and GetErrors should return a collection with a single element equal to the inner value returned by validate``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let get _ = ""
    let set _ _ = ""
    let validate m = ValueSome (string<int> m)

    let binding = twoWayValidate name get set validate
    let vm = TestVm(m1, binding)
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors = true @>
    test <@ vm'.GetErrors name |> Seq.cast |> Seq.toList = [(validate m1).Value] @>

    vm.UpdateModel m2

    test <@ vm'.HasErrors = true @>
    test <@ vm'.GetErrors name |> Seq.cast |> Seq.toList = [(validate m2).Value] @>


  [<Property>]
  let ``when validate returns no ValueNone after returning ValueSome, HasErrors should return false and GetErrors should return an empty collection``
      ([<IdentifierName>] name: string) (m1: int) =
    property {
      let! m2 = Gen.auto<int> |> Gen.notEqualTo m1

      let get _ = ""
      let set _ _ = ""
      let validate m =
        if m = m1
        then ValueSome (string<int> m)
        else ValueNone

      let binding = twoWayValidate name get set validate
      let vm = TestVm(m1, binding)
      let vm' = vm :> INotifyDataErrorInfo

      test <@ vm'.HasErrors = true @>
      test <@ vm'.GetErrors name |> Seq.cast |> Seq.toList = [(validate m1).Value] @>

      vm.UpdateModel m2

      test <@ vm'.HasErrors = false @>
      test <@ vm'.GetErrors name |> Seq.cast |> Seq.isEmpty @>
    }


  /// <summary>
  /// XAML reads <see cref="INotifyDataErrorInfo.HasErrors"/> often, so a read must not allocate:
  /// neither when it stops at a binding with errors, nor when it checks every binding and finds none.
  /// </summary>
  [<Theory>]
  [<InlineData(true)>]
  [<InlineData(false)>]
  let ``HasErrors must not allocate`` (hasErrors: bool) =
    let get _ = ""
    let set _ _ = ""
    let validateNever _ = ValueNone
    let bindings =
      [ twoWayValidate "First" get set validateNever
        twoWayValidate "Second" get set Validity.tryError
        twoWayValidate "Third" get set validateNever ]
    let model = if hasErrors then Invalid "wrong" else Valid
    let vm = TestVm(model, bindings) :> INotifyDataErrorInfo

    let allocated = allocatedBytes (fun () -> for _ in 1 .. 1000 do vm.HasErrors |> ignore)

    test <@ vm.HasErrors = hasErrors @>
    test <@ allocated = 0L @>



module EntityValidation =

  let private entityBinding : Binding<Period, obj> = Binding.entityValidation Period.errors

  let private errorsOf (vm: INotifyDataErrorInfo) (name: string | null) =
    vm.GetErrors name |> Seq.cast<string> |> Seq.toList


  /// <summary>
  /// A caller asks <see cref="INotifyDataErrorInfo.GetErrors"/> for the errors of the whole object
  /// with <see langword="null"/> or with an empty name, and both must work.
  /// </summary>
  [<Fact>]
  let ``GetErrors must return the entity-level errors for null and for an empty name`` () =
    let vm = TestVm({ Start = 2; End = 1 }, entityBinding)
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors @>
    test <@ errorsOf vm' null = [ "the start must not be later than the end" ] @>
    test <@ errorsOf vm' "" = [ "the start must not be later than the end" ] @>

    vm.UpdateModel { Start = 1; End = 2 }

    test <@ vm'.HasErrors = false @>
    test <@ errorsOf vm' null = [] @>
    test <@ errorsOf vm' "" = [] @>


  /// <summary>
  /// A listener reads the first value of <see cref="INotifyDataErrorInfo.HasErrors"/> when it subscribes,
  /// so errors of the initial model are not a change.
  /// </summary>
  [<Fact>]
  let ``when the errors are there from the start, must trigger PC on HasErrors only when they are gone`` () =
    let vm = TestVm({ Start = 2; End = 1 }, entityBinding)
    let announced = hasErrorsAnnouncements vm

    vm.UpdateModel { Start = 3; End = 1 } // the same errors
    vm.UpdateModel { Start = 1; End = 2 } // no errors

    Assert.Equal<bool> ([ false ], announced)


  /// <summary>
  /// After <see cref="INotifyDataErrorInfo.ErrorsChanged"/> with an empty name a view reads the errors of the whole model again,
  /// so every change of them must raise it. <see cref="INotifyDataErrorInfo.HasErrors"/> only says whether there are errors,
  /// so one error in place of another must not raise <see cref="INotifyPropertyChanged.PropertyChanged"/> for it.
  /// </summary>
  [<Fact>]
  let ``when the errors change, must trigger EC for the empty name, and PC on HasErrors only when they appear or are gone`` () =
    let binding : Binding<Validity, obj> = Binding.entityValidation Validity.errors
    let vm = TestVm(Valid, binding)
    let announcedErrors = entityErrorsAnnouncements vm
    let announcedHasErrors = hasErrorsAnnouncements vm

    vm.UpdateModel (Invalid "wrong")
    vm.UpdateModel (Invalid "still wrong") // another error
    vm.UpdateModel (Invalid "still wrong") // the same error
    vm.UpdateModel Valid

    Assert.Equal<string list> ([ [ "wrong" ]; [ "still wrong" ]; [] ], announcedErrors)
    Assert.Equal<bool> ([ true; false ], announcedHasErrors)


  /// <summary>
  /// <see cref="INotifyPropertyChanged.PropertyChanged"/> with an empty name tells a view that all properties changed,
  /// and the view reads all of them again. The entity-level validation is a binding with an empty name,
  /// so an update must not raise the event for it, although it does for the binding of a property.
  /// </summary>
  [<Fact>]
  let ``when the model is updated, must never trigger PC for the empty name`` () =
    let vm = TestVm({ Start = 1; End = 2 }, [ oneWay (fun (period: Period) -> period.Start) "Start"; entityBinding ])

    // The start changes in each update
    vm.UpdateModel { Start = 3; End = 2 }
    vm.UpdateModel { Start = 1; End = 5 }
    vm.UpdateModel { Start = 7; End = 7 }

    test <@ vm.NumPcTriggersFor "" = 0 @>
    test <@ vm.NumPcTriggersFor "Start" = 3 @>


  /// A control that shows the errors of one property must not show the errors of the whole model, and the other way round.
  [<Fact>]
  let ``entity-level errors and the errors of a property must not mix`` () =
    let propertyBinding =
      twoWayValidate
        "Start"
        (fun (period: Period) -> period.Start)
        (fun _ _ -> "" :> obj)
        (fun period -> if period.Start < 0 then ValueSome "the start must not be negative" else ValueNone)
    let vm = TestVm({ Start = -1; End = -2 }, [ propertyBinding; entityBinding ]) // both have errors
    let vm' = vm :> INotifyDataErrorInfo

    test <@ errorsOf vm' "Start" = [ "the start must not be negative" ] @>
    test <@ errorsOf vm' null = [ "the start must not be later than the end" ] @>

    vm.UpdateModel { Start = -1; End = 1 } // only the property has errors

    test <@ vm'.HasErrors @>
    test <@ errorsOf vm' "Start" = [ "the start must not be negative" ] @>
    test <@ errorsOf vm' null = [] @>

    vm.UpdateModel { Start = 1; End = 0 } // only the period has errors

    test <@ vm'.HasErrors @>
    test <@ errorsOf vm' "Start" = [] @>
    test <@ errorsOf vm' null = [ "the start must not be later than the end" ] @>

    vm.UpdateModel { Start = 0; End = 1 }

    test <@ vm'.HasErrors = false @>


module Cmd =


  [<Property>]
  let ``the retrieved command's Execute should call dispatch once with the inner value returned by exec``
      ([<IdentifierName>] name: string) (m: int) ([<NullableObj>] p: obj | null) =
    let exec m = if m < 0 then ValueNone else ValueSome (string m)
    let canExec m = m < 0

    let binding = cmd exec canExec name
    let vm = TestVm(m, binding)

    (vm.Get name : ICommand).Execute(p)

    match exec m with
    | ValueSome msg -> test <@ vm.Dispatches = [msg] @>
    | ValueNone -> test <@ vm.Dispatches = [] @>


  [<Property>]
  let ``the retrieved command's CanExecute should return the value returned by canExec``
      ([<IdentifierName>] name: string) (m: int) ([<NullableObj>] p: obj | null) =
    let exec m = if m < 0 then ValueNone else ValueSome (string m)
    let canExec m = m < 0

    let binding = cmd exec canExec name
    let vm = TestVm(m, binding)

    test <@ (vm.Get name : ICommand).CanExecute(p) = canExec m @>


  [<Property>]
  let ``when model is updated, should trigger CanExecuteChanged iff the output of canExec changes``
      ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let exec m = if m < 0 then ValueNone else ValueSome (string m)
    let canExec m = m < 0

    let binding = cmd exec canExec name
    let vm = TestVm(m1, binding)

    vm.TrackCecTriggersFor name
    vm.UpdateModel m2

    test <@ vm.NumCecTriggersFor name = if canExec m1 = canExec m2 then 0 else 1 @>


  [<Property>]
  let ``when model is updated, should never trigger PC`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let exec m = if m < 0 then ValueNone else ValueSome (string m)
    let canExec m = m < 0

    let binding = cmd exec canExec name
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor name = 0 @>



module CmdParam =


  [<Property>]
  let ``the retrieved command's Execute should call dispatch once with the inner value returned by exec``
      ([<IdentifierName>] name: string) (m: int) (p: string) =
    let exec (p: string) m = if p.Length + m < 0 then ValueNone else ValueSome (string m + p)
    let canExec (p: string) m = p.Length + m < 0

    let binding = cmdParam name exec canExec
    let vm = TestVm(m, binding)

    (vm.Get name : ICommand).Execute(p)

    match exec p m with
    | ValueSome msg -> test <@ vm.Dispatches = [msg] @>
    | ValueNone -> test <@ vm.Dispatches = [] @>


  [<Property>]
  let ``the retrieved command's CanExecute should return the value returned by canExec``
      ([<IdentifierName>] name: string) (m: int) (p: string) =
    let exec (p: string) m = if p.Length + m < 0 then ValueNone else ValueSome (string m + p)
    let canExec (p: string) m = p.Length + m < 0

    let binding = cmdParam name exec canExec
    let vm = TestVm(m, binding)

    test <@ (vm.Get name : ICommand).CanExecute(p) = canExec p m @>


  [<Property>]
  let ``when model is updated, should always trigger CanExecuteChanged`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let exec (p: string) m = if p.Length + m < 0 then ValueNone else ValueSome (string m + p)
    let canExec (p: string) m = p.Length + m < 0

    let binding = cmdParam name exec canExec
    let vm = TestVm(m1, binding)

    vm.TrackCecTriggersFor name
    vm.UpdateModel m2

    test <@ vm.NumCecTriggersFor name = 1 @>


  [<Property>]
  let ``when model is updated, should never trigger PC`` ([<IdentifierName>] name: string) (m1: int) (m2: int) =
    let exec (p: string) m = if p.Length + m < 0 then ValueNone else ValueSome (string m + p)
    let canExec (p: string) m = p.Length + m < 0

    let binding = cmdParam name exec canExec
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor name = 0 @>



module SubModel =


  [<Property>]
  let ``when retrieved and getModel returns ValueSome, should return a ViewModel whose CurrentModel is the inner value returned by getModel``
      ([<IdentifierName>] name: string) (sticky: bool) =
    property {
      let! m1 = Gen.auto<byte * int>
      let! m2 = Gen.auto<byte * int>

      let getModel (m: byte * int) = (snd m) / 2 |> ValueSome
      let toMsg _ = ""

      let binding = subModel name getModel toMsg [] sticky
      let vm = TestVm(m1, binding)

      test <@ (vm.Get name : IViewModel<int, obj>).CurrentModel = (getModel m1).Value @>

      vm.UpdateModel m2

      test <@ (vm.Get name : IViewModel<int, obj>).CurrentModel = (getModel m2).Value @>
    }


  [<Property>]
  let ``when retrieved initially and getModel returns ValueNone, should return null``
      ([<IdentifierName>] name: string) (sticky: bool) =
    property {
      let! m = Gen.auto<byte * int>

      let getModel _ = ValueNone
      let toMsg _ = ""

      let binding = subModel name getModel toMsg [] sticky
      let vm = TestVm(m, binding)

      test <@ vm.Get name |> isNull @>
    }


  [<Property>]
  let ``when retrieved after update and getModel changes between ValueSome and ValueNone, should return null if sticky is false, otherwise the last non-null value``
      ([<IdentifierName>] name: string) (sticky: bool) =
    property {
      let! m1 = Gen.auto<byte * int>
      let! m2 = Gen.auto<byte * int> |> Gen.notEqualTo m1
      let! m3 = Gen.auto<byte * int> |> Gen.notEqualTo m1  |> Gen.notEqualTo m2

      let getModel (m: byte * int) =
        if m = m1 then (snd m) / 2 |> ValueSome
        elif m = m2 then ValueNone
        elif m = m3 then (snd m) / 3 |> ValueSome
        else failwith "Should never happen"
      let toMsg _ = ""

      let binding = subModel name getModel toMsg [] sticky
      let vm = TestVm(m1, binding)

      test <@ (vm.Get name : IViewModel<int, obj>).CurrentModel = (getModel m1).Value @>

      vm.UpdateModel m2

      if sticky then
        test <@ (vm.Get name : IViewModel<int, obj>).CurrentModel = (getModel m1).Value @>
      else
        test <@ vm.Get name |> isNull @>

      vm.UpdateModel m3

      test <@ (vm.Get name : IViewModel<int, obj>).CurrentModel = (getModel m3).Value @>
    }


  [<Property>]
  let ``when model is updated, should trigger PC once iff getModel changes from ValueNone to ValueSome, or from ValueSome to ValueNone when sticky is false``
      ([<IdentifierName>] name: string) (sticky: bool) =
    property {
      let! m1 = Gen.auto<byte * int>
      let! m2 = Gen.auto<byte * int> |> Gen.notEqualTo m1

      let getModel (m: byte * int) = if snd m < 0 then ValueNone else (snd m) / 2 |> ValueSome
      let toMsg _ = ""

      let binding = subModel name getModel toMsg [] sticky
      let vm = TestVm(m1, binding)

      vm.UpdateModel m2

      let wasSome = (getModel m1).IsSome
      let wasNone = (getModel m1).IsNone
      let isSome = (getModel m2).IsSome
      let isNone = (getModel m2).IsNone
      test <@ vm.NumPcTriggersFor name =
                if wasNone && isSome then 1
                elif wasSome && isNone && not sticky then 1
                else 0 @>
    }


  [<Property>]
  let ``smoke test: when a sub-model OneWay binding is retrieved, returns the value returned by get``
      ([<IdentifierName>] name: string) (subName: string) (sticky: bool) =
    property {
      let! m = Gen.auto<byte * int>

      let getModel = snd >> ValueSome
      let toMsg _ = ""
      let subGet = string<int>

      let subBinding = oneWay subGet subName
      let binding = subModel name getModel toMsg [subBinding] sticky
      let vm = TestVm(m, binding)

      test <@ (vm.Get name : DynamicViewModel<int, obj>).Get subName = ((getModel m).Value |> subGet) @>
    }


  [<Property>]
  let ``smoke test: when a sub-model TwoWay binding is set, dispatches the value returned by set transformed by toMsg``
      ([<IdentifierName>] name: string) (subName: string) (p: string) (sticky: bool) =
    property {
      let! m = Gen.auto<byte * int>

      let getModel : byte * int -> int voption = snd >> ValueSome
      let toMsg = String.length
      let subGet : int -> string = string
      let subSet (p: string) (m: int) = p + string m

      let subBinding = twoWay subGet subSet subName
      let binding = subModel name getModel toMsg [subBinding] sticky
      let vm = TestVm(m, binding)

      (vm.Get name : DynamicViewModel<int, string>).Set subName p

      test <@ vm.Dispatches = [subSet p (getModel m).Value |> toMsg] @>
    }


  [<Property>]
  let ``setMsgWithModel given current model after new submodel created``
      ([<IdentifierName>] name: string) (subName: string) (initialModel: int) =
    property {
      let! newModel = Gen.auto<int> |> Gen.notEqualTo initialModel

      let subBinding = cmd ValueSome (fun _ -> true) subName
      let binding =
        Binding.SubModel.opt [subBinding] name
        |> Binding.mapModel (fun m -> if m <> initialModel then Some m else None)
        |> Binding.setMsgWithModel id
      let vm = TestVm(initialModel, binding)

      vm.UpdateModel newModel
      let subVm = vm.Get name : DynamicViewModel<int, int>
      let command = subVm.Get subName : ICommand
      command.Execute(true)

      test <@ vm.Dispatches = [newModel] @>
    }


module SubModelSeq =

  let private testObservableCollectionContainsExpectedItems (vm: DynamicViewModel<Guid list, (Guid * obj)>) name expected =
    let actual =
      vm.Get name
      |> unbox<ObservableCollection<DynamicViewModel<Guid, obj>>>
      |> Seq.map IViewModel.currentModel
      |> Seq.toList
    test <@ expected = actual @>

  [<Property>]
  let ``when retrieved, should return an ObservableCollection with ViewModels whose CurrentModel is the corresponding value returned by getModels``
      ([<IdentifierName>] name: string) (m: Guid list) =
    let getModels = id
    let getId = id
    let toMsg = id

    let binding = subModelSeq name getModels getId toMsg []
    let vm = TestVm(m, binding)

    testObservableCollectionContainsExpectedItems vm name m


  [<Property>]
  let ``when model is updated, should never trigger PC``
      ([<IdentifierName>] name: string) (m1: Guid list) (m2: Guid list) =  // because this binding should only trigger CC
    let getModels = id
    let getId = id
    let toMsg = id

    let binding = subModelSeq name getModels getId toMsg []
    let vm = TestVm(m1, binding)

    vm.UpdateModel m2

    test <@ vm.NumPcTriggersFor name = 0 @>


  [<Property>]
  let ``given elements are the same, when model is updated, should not trigger CC``
      ([<IdentifierName>] name: string) (m: Guid list) =
    let getModels = id
    let getId = id
    let toMsg = id

    let binding = subModelSeq name getModels getId toMsg []
    let vm = TestVm(m, binding)

    vm.TrackCcTriggersFor name

    vm.UpdateModel m

    test <@ vm.NumCcTriggersFor name = 0 @>


  [<Property>]
  let ``smoke test: when a sub-model OneWay binding is retrieved, returns the value returned by get``
      ([<IdentifierName>] name: string) (subName: string) (m: Guid list) =
    let getModels = id
    let getId = id
    let toMsg = id
    let subGet = string

    let subBinding = oneWay subGet subName
    let binding = subModelSeq name getModels getId toMsg [subBinding]
    let vm = TestVm(m, binding)

    let actual =
      vm.Get name
      |> unbox<ObservableCollection<DynamicViewModel<Guid, obj>>>
      |> Seq.map (fun vm -> vm.Get subName |> unbox<string>)
      |> Seq.toList

    let expected = getModels m |> Seq.map subGet |> Seq.toList
    test <@ expected = actual @>


  [<Property>]
  let ``smoke test: when a sub-model TwoWay binding is set, dispatches the value returned by set transformed by toMsg``
      ([<IdentifierName>] name: string) (subName: string) (m: Guid list) (p: string) =
    let getModels = id
    let getId = string
    let toMsg (id: string, subMsg: string) = (id + subMsg).Length
    let subGet = string
    let subSet (p: string) (m: Guid) = p + string m

    let subBinding = twoWay subGet subSet subName
    let binding = subModelSeq name getModels getId toMsg [subBinding]
    let vm = TestVm(m, binding)

    vm.Get name
    |> unbox<ObservableCollection<DynamicViewModel<Guid, string>>>
    |> Seq.iter (fun vm -> vm.Set subName p)

    let expected = m |> getModels |> List.map (fun m -> (getId m, subSet p m) |> toMsg)
    test <@ expected = vm.Dispatches @>



module SubModelErrors =

  let private childBinding : Binding<Validity, obj> =
    "Value" |> Binding.oneWay id |> Binding.addValidation Validity.errors

  // The child has the value of the model of the parent, and there is no child while that has none
  let private optionalChild name : Binding<Validity voption, string> =
    subModel name id (fun _ -> "") [ childBinding ] false

  // The model of the parent is the key and the model of each child
  let private items name : Binding<(string * Validity) list, string> =
    subModelSeq name id fst (fun (_: string * obj) -> "") [ childBinding |> Binding.mapModel snd ]

  // The model of the parent is the model of the child and whether its errors count
  type private ChildCounting = { Child: Validity; Counts: bool }

  let private childThatCountsWhen name : Binding<ChildCounting, string> =
    subModel name (fun (m: ChildCounting) -> ValueSome m.Child) (fun _ -> "") [ childBinding ] false

  let private hasErrors (vm: obj) = (vm :?> INotifyDataErrorInfo).HasErrors


  /// <summary>
  /// Counting must be asked for with <see cref="Binding.addSubModelErrors"/>, so existing view models behave as before.
  /// </summary>
  [<Fact>]
  let ``without addSubModelErrors, the errors of the child must not count`` () =
    let vm = TestVm(ValueSome (Invalid "first"), optionalChild "Child")
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors (vm.Get "Child") @>
    test <@ hasErrors vm = false @>

    vm.UpdateModel (ValueSome (Invalid "second"))

    test <@ hasErrors vm = false @>
    Assert.Empty announced


  /// A listener reads the first value when it subscribes, so errors that a child has from the start are not a change.
  [<Fact>]
  let ``when the child has errors from the start, HasErrors of the parent must be true without triggering PC`` () =
    let vm = TestVm(ValueSome (Invalid "wrong"), optionalChild "Child" |> Binding.addSubModelErrors)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors vm @>
    Assert.Empty announced


  /// The parent updates the child during its own update and compares once at the end.
  [<Fact>]
  let ``subModel: when the child gets and loses errors, HasErrors of the parent must follow and trigger PC once per change`` () =
    let vm = TestVm(ValueSome Valid, optionalChild "Child" |> Binding.addSubModelErrors)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors vm = false @>

    vm.UpdateModel (ValueSome (Invalid "wrong"))
    test <@ hasErrors vm @>

    vm.UpdateModel (ValueSome (Invalid "still wrong"))
    test <@ hasErrors vm @>

    vm.UpdateModel (ValueSome Valid)
    test <@ hasErrors vm = false @>

    // Nothing for the second update: the error of the child changed, but not whether there is one
    Assert.Equal<bool> ([ true; false ], announced)


  /// A child that an update creates or removes changes the result, as a child does that changes its errors.
  [<Fact>]
  let ``subModelOpt: when a child with errors appears and disappears, HasErrors of the parent must follow`` () =
    let vm = TestVm(ValueNone, optionalChild "Child" |> Binding.addSubModelErrors)
    let announced = hasErrorsAnnouncements vm

    vm.UpdateModel (ValueSome (Invalid "wrong")) // the child appears with errors
    test <@ hasErrors vm @>

    vm.UpdateModel ValueNone // the child disappears
    test <@ hasErrors vm = false @>

    Assert.Equal<bool> ([ true; false ], announced)


  /// <summary>
  /// <see cref="INotifyDataErrorInfo.HasErrors"/> says whether any child has errors,
  /// so a second child with errors does not change it.
  /// </summary>
  [<Fact>]
  let ``subModelSeq: when a child gets and loses errors, HasErrors of the parent must follow and trigger PC once per change`` () =
    let vm = TestVm([ "first", Valid; "second", Valid ], items "Items" |> Binding.addSubModelErrors)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors vm = false @>

    vm.UpdateModel [ "first", Valid; "third", Invalid "wrong" ] // the second child is replaced by a child with errors
    test <@ hasErrors vm @>

    vm.UpdateModel [ "first", Valid; "third", Invalid "wrong"; "fourth", Invalid "wrong" ] // another child with errors appears
    test <@ hasErrors vm @>

    vm.UpdateModel [ "first", Valid; "second", Valid ] // both are replaced by a child without errors
    test <@ hasErrors vm = false @>

    // Nothing for the second update: the parent had errors already
    Assert.Equal<bool> ([ true; false ], announced)


  /// Without a key the view models are matched by position: an update changes them in place and adds or removes them at the end.
  [<Fact>]
  let ``unkeyed subModelSeq: when a child gets and loses errors, HasErrors of the parent must follow and trigger PC once per change`` () =
    let binding : Binding<Validity list, obj> = Binding.subModelSeq (getSubModels = id, bindings = [ childBinding ]) "Items"
    let vm = TestVm([ Valid; Valid ], binding |> Binding.addSubModelErrors)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors vm = false @>

    vm.UpdateModel [ Valid; Invalid "wrong" ] // the second child gets errors
    test <@ hasErrors vm @>

    vm.UpdateModel [ Valid; Invalid "wrong"; Invalid "wrong" ] // another child with errors appears
    test <@ hasErrors vm @>

    vm.UpdateModel [ Valid ] // the children with errors disappear
    test <@ hasErrors vm = false @>

    // Nothing for the second update: the parent had errors already
    Assert.Equal<bool> ([ true; false ], announced)


  /// A window and a dialog add their child when they open and remove it when they close, and the parent must announce both.
  [<Theory>]
  [<InlineData(WindowKind.Window)>]
  [<InlineData(WindowKind.Dialog)>]
  let ``window or dialog: when a child with errors is opened and closed, HasErrors of the parent must follow and trigger PC once per change`` (kind: WindowKind) =
    let binding = windowChild kind (fun args -> DynamicViewModel<Validity, obj>(args, [ childBinding ])) "Child"
    let vm = TestVm(ValueNone, binding |> Binding.addSubModelErrors)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors vm = false @>

    openWithoutShowing vm "Child" (Invalid "wrong") |> ignore
    vm.UpdateModel (ValueSome (Invalid "wrong")) // ends as the update that opens it: the parent compares its HasErrors
    test <@ hasErrors vm @>

    vm.UpdateModel ValueNone // closes it
    test <@ hasErrors vm = false @>

    Assert.Equal<bool> ([ true; false ], announced)


  /// <summary>
  /// A view model with a child for each type of an entity counts only the child of the selected type,
  /// so a change of the selection alone can change <see cref="INotifyDataErrorInfo.HasErrors"/>.
  /// </summary>
  [<Fact>]
  let ``addSubModelErrorsWhen: when the predicate changes, HasErrors of the parent must follow and trigger PC once per change`` () =
    let notCounted = { Child = Invalid "wrong"; Counts = false }
    let binding = childThatCountsWhen "Child" |> Binding.addSubModelErrorsWhen (fun (m: ChildCounting) -> m.Counts)
    let vm = TestVm(notCounted, binding)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors (vm.Get "Child") @>
    test <@ hasErrors vm = false @>

    vm.UpdateModel { notCounted with Counts = true }
    test <@ hasErrors vm @>

    vm.UpdateModel { Child = Invalid "still wrong"; Counts = true } // the predicate holds as before
    vm.UpdateModel { Child = Invalid "still wrong"; Counts = false }
    test <@ hasErrors vm = false @>

    // Nothing for the second update: neither the predicate nor whether the child has errors changed
    Assert.Equal<bool> ([ true; false ], announced)


  /// <summary>
  /// <see cref="Binding.addLazy"/> wraps the binding in a layer of its own. The predicate must get the model
  /// whether the marker is above or below that layer.
  /// </summary>
  [<Theory>]
  [<InlineData(true)>] // the marker is below addLazy
  [<InlineData(false)>] // the marker is above addLazy
  let ``addSubModelErrorsWhen: the order relative to addLazy must not matter`` (markerBelowLazy: bool) =
    let child = childThatCountsWhen "Child"
    let counts (m: ChildCounting) = m.Counts
    let binding =
      if markerBelowLazy then child |> Binding.addSubModelErrorsWhen counts |> Binding.addLazy (=)
      else child |> Binding.addLazy (=) |> Binding.addSubModelErrorsWhen counts
    let counted = { Child = Invalid "wrong"; Counts = true }
    let vm = TestVm(counted, binding)
    let announced = hasErrorsAnnouncements vm

    test <@ hasErrors vm @>

    vm.UpdateModel { counted with Counts = false } // only the answer of the predicate changes

    test <@ hasErrors vm = false @>
    Assert.Equal<bool> ([ false ], announced)


  /// Bindings whose names put the notification of the binding named HasErrors before those of the validation,
  /// and whose values change independently of each other
  let private bindingsWithHasErrors : Binding<ValidityPair, string> list =
    [ Binding.OneWayT.id "HasErrors" |> Binding.mapModel (fun (pair: ValidityPair) -> pair.First) |> Binding.boxT
      Binding.OneWayT.id "Own" |> Binding.addValidation (fun (pair: ValidityPair) -> Validity.errors pair.Second) |> Binding.boxT ]

  let private argsOf (model: ValidityPair) : ViewModelArgs<ValidityPair, string> =
    { initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none }


  /// <summary>
  /// A parent reads the notification of a binding named HasErrors as one about the errors. A handler of a later event
  /// of the same update can still change the errors back, so the parent must not take the value in between.
  /// </summary>
  [<Fact>]
  let ``when a child has a binding named HasErrors and a handler changes its errors back during an update, the parent must not trigger PC on HasErrors`` () =
    let model = { First = Valid; Second = Valid }
    let child = DynamicViewModel<ValidityPair, string>(argsOf model, bindingsWithHasErrors)
    let counted = Binding.SubModelT.req (fun _ -> child) "Child" |> Binding.addSubModelErrors |> Binding.boxT
    let parent = DynamicViewModel<ValidityPair, string>(argsOf model, [ counted ])
    let announced = hasErrorsAnnouncements parent
    (child :> INotifyDataErrorInfo).ErrorsChanged.Add (fun _ ->
      if hasErrors child then
        IViewModel.updateModel (child, { First = Invalid "shown"; Second = Valid }))

    IViewModel.updateModel (child, { First = Invalid "shown"; Second = Invalid "wrong" })

    test <@ hasErrors parent = false @>
    Assert.Equal<bool> ([], announced)


  /// The notification of a binding named HasErrors and that of the errors have one name, so one of them is enough.
  [<Fact>]
  let ``when a binding named HasErrors or the errors change, must trigger PC on HasErrors once per update`` () =
    let vm = DynamicViewModel<ValidityPair, string>(argsOf { First = Valid; Second = Valid }, bindingsWithHasErrors)
    let announced = hasErrorsAnnouncements vm

    IViewModel.updateModel (vm, { First = Invalid "shown"; Second = Invalid "wrong" }) // both change
    IViewModel.updateModel (vm, { First = Invalid "other"; Second = Invalid "wrong" }) // only the binding
    IViewModel.updateModel (vm, { First = Invalid "other"; Second = Valid }) // only the errors

    Assert.Equal<bool> ([ true; true; false ], announced)


  /// A marker in the wrong place would silently do nothing, so the view model logs an error that names the binding.
  [<Fact>]
  let ``when the marker is on a binding that creates no child view models, it must be ignored and an error must be logged`` () =
    let logger = ErrorLogger()
    let args = { initialModel = "text"; dispatch = ignore; loggingArgs = { LoggingViewModelArgs.none with log = logger } }

    let vm = DynamicViewModel<string, string>(args, [ oneWay id "Text" |> Binding.addSubModelErrors ])

    test <@ hasErrors vm = false @>
    // Logged once, when the view model registers the binding; it names the binding, so that the application can find it
    let error = Assert.Single logger.Errors
    test <@ error.Contains "Text" @>


  /// <summary>
  /// XAML reads <see cref="INotifyDataErrorInfo.HasErrors"/> often, so counting a child must not make a read allocate.
  /// </summary>
  [<Theory>]
  [<InlineData(true)>] // the child has errors
  [<InlineData(false)>] // the child has none
  let ``HasErrors with a counted child must not allocate`` (childHasErrors: bool) =
    let model = if childHasErrors then ValueSome (Invalid "wrong") else ValueSome Valid
    let vm = TestVm(model, optionalChild "Child" |> Binding.addSubModelErrors) :> INotifyDataErrorInfo

    let allocated = allocatedBytes (fun () -> for _ in 1 .. 1000 do vm.HasErrors |> ignore)

    test <@ vm.HasErrors = childHasErrors @>
    test <@ allocated = 0L @>


  /// A layer that wraps the marked binding
  type LayerAboveMarker =
    | Lazy = 0
    | AlterMsgStream = 1


  /// <summary>
  /// Below <see cref="Binding.addLazy"/> or <see cref="Binding.alterMsgStream"/> the predicate takes the model
  /// through that layer, which boxes a value type. The view model therefore calls the predicate when the model changes,
  /// and not on every read of <see cref="INotifyDataErrorInfo.HasErrors"/>.
  /// </summary>
  [<Theory>]
  [<InlineData(LayerAboveMarker.Lazy)>]
  [<InlineData(LayerAboveMarker.AlterMsgStream)>]
  let ``HasErrors must not allocate when the marker is below addLazy or alterMsgStream`` (layer: LayerAboveMarker) =
    // The model is a struct, so reading it through the Get of such a layer would box it
    let counted = optionalChild "Child" |> Binding.addSubModelErrors
    let binding =
      match layer with
      | LayerAboveMarker.Lazy -> counted |> Binding.addLazy (=)
      | LayerAboveMarker.AlterMsgStream -> counted |> Binding.alterMsgStream id
      | _ -> invalidArg (nameof layer) $"Unknown layer: {layer}"
    let vm = TestVm(ValueSome (Invalid "wrong"), binding) :> INotifyDataErrorInfo

    let allocated = allocatedBytes (fun () -> for _ in 1 .. 1000 do vm.HasErrors |> ignore)

    test <@ vm.HasErrors @>
    test <@ allocated = 0L @>


module SubModelSelectedItem =


  [<Property>]
  let ``Should return the VM corresponding to the ID that has been set`` ([<IdentifierName>] subModelSeqName: string) =
    property {
      let! selectedItemName = identifierNameGen |> Gen.notEqualTo subModelSeqName
      let! m = Gen.auto<int * Guid list>
      let! selectedSubModel =
        match snd m with
        | [] -> Gen.constant ValueNone
        | xs -> Gen.item xs |> Gen.map ValueSome

      let getModels : int * Guid list -> Guid list = snd
      let getId : Guid -> string = string
      let toMsg = snd

      let get _ = selectedSubModel |> ValueOption.map getId
      let set _ _ = ""

      let subModelSeqBinding = subModelSeq subModelSeqName getModels getId toMsg []
      let selectedItemBinding = subModelSelectedItem selectedItemName subModelSeqName get set

      let vm = TestVm(m, [subModelSeqBinding; selectedItemBinding])

      match selectedSubModel with
      | ValueNone ->
          test <@ vm.Get selectedItemName = null @>
      | ValueSome sm ->
          test <@ (vm.Get selectedItemName |> unbox<IViewModel<Guid, string>>) |> Option.ofObj |> Option.map (fun vm -> vm.CurrentModel)
                   = (m |> getModels |> List.tryFind (fun x -> getId x = getId sm))
               @>
    }


  [<Property>]
  let ``when set, should dispatch the message returned by set`` ([<IdentifierName>] subModelSeqName: string) =
    property {
      let! selectedItemName = identifierNameGen |> Gen.notEqualTo subModelSeqName
      let! m = Gen.auto<int * Guid list>
      let! selectedSubModel =
        match snd m with
        | [] -> Gen.constant ValueNone
        | xs -> Gen.item xs |> Gen.map ValueSome

      let getModels : int * Guid list -> Guid list = snd
      let getId : Guid -> string = string
      let toMsg = snd

      let get _ = selectedSubModel |> ValueOption.map getId
      let set (p: string voption) (m: int * Guid list) =
        p |> ValueOption.map (String.length >> (+) (fst m))

      let subModelSeqBinding = subModelSeq subModelSeqName getModels getId toMsg []
      let selectedItemBinding = subModelSelectedItem selectedItemName subModelSeqName get set

      let vm = TestVm(m, [subModelSeqBinding; selectedItemBinding])

      let selectedVm =
        selectedSubModel |> ValueOption.bind (fun sm ->
          vm.Get subModelSeqName
          |> unbox<ObservableCollection<DynamicViewModel<Guid, int voption>>>
          |> Seq.tryFind (fun vm -> vm |> IViewModel.currentModel |> getId = getId sm)
          |> ValueOption.ofOption
        )
        |> ValueOption.toObj

      vm.Set selectedItemName selectedVm

      test <@ vm.Dispatches = [ set (selectedSubModel |> ValueOption.map getId) m ] @>
    }

  [<Fact>]
  let ``attempting to select a nonexistent item throws RuntimeBinderException`` () =
    let selectedItemName = "Foo"
    let subModelSeqName = "Bar"
    let bindings =
      [ selectedItemName |> Binding.subModelSelectedItem (subModelSeqName, Some, (fun _ -> ""))
        subModelSeqName |> Binding.subModelSeq ((fun _ -> []), (fun _ -> ""), []) ]
    let mutable error : string option = None
    let loggingArgs =
      { LoggingViewModelArgs.none
        with
          log =
            { new ILogger
              with
                member _.BeginScope _ = { new IDisposable with member _.Dispose() = () }
                member _.IsEnabled _ = true
                member _.Log (_, _, state, ex, formatter) = error <- formatter.Invoke(state, ex) |> Some } }
    let viewModelArgs = ViewModelArgs.create 0.0 ignore "main" loggingArgs
    let vm = DynamicViewModel(viewModelArgs, bindings)

    raises<Microsoft.CSharp.RuntimeBinder.RuntimeBinderException> <@ vm.Get selectedItemName @>
    test <@ error.Value.Contains "TryGetMember FAILED: Failed to find an element" @>



module CacheEffect =

  [<Property>]
  let ``model mapping called exactly once when Get called twice``
      ([<IdentifierName>] name: string) (model: int) (bindingComponsitionOrder: bool) =
    let mapping = InvokeTester id
    let cachingAndMapping =
      if bindingComponsitionOrder
      then Binding.mapModel mapping.Fn >> Binding.addCaching
      else Binding.addCaching >> Binding.mapModel mapping.Fn
    let binding =
      name
      |> Binding.OneWay.id
      |> cachingAndMapping
    let vm = TestVm(model, binding)

    vm.Get name |> ignore // populate cache
    vm.Get name |> ignore

    test <@ 1 = mapping.Count @>


  [<Fact>]
  let ``second Get returns new model after first Get and then Update`` () =
    let name = ""
    let model = 0
    let newModel = 1
    let binding =
      name
      |> Binding.OneWay.id
      |> Binding.addCaching
    let vm = TestVm(model, binding)

    vm.Get name |> ignore   // populate cache
    vm.UpdateModel newModel // clear cache
    let actual = vm.Get name |> unbox

    test <@ newModel = actual @>


  [<Fact>]
  let ``cache not cleared on Set`` () =
    let name = ""
    let initialModel = 0
    let newModel = 1
    let mapping = InvokeTester (fun x -> x)
    let binding =
      name
      |> Binding.TwoWay.id
      |> Binding.mapModel mapping.Fn
      |> Binding.addCaching
    let vm = TestVm(initialModel, binding)

    vm.Get name |> ignore // populate cache
    vm.Set name newModel
    mapping.Reset()       // Set calls mapping function, so reset count
    let actual = vm.Get name |> unbox

    test <@ initialModel = actual @>
    test <@ 0 = mapping.Count @>



module LazyEffect =

  [<Fact>]
  let ``model mapping called exactly once on initialize`` () =
    let name = ""
    let model = 0
    let mapping = InvokeTester id
    let binding =
      name
      |> Binding.TwoWay.id<int>
      |> Binding.addLazy (=)
      |> Binding.addLazy (=)
      |> Binding.mapModel mapping.Fn

    TestVm(model, binding) |> ignore

    test <@ 1 = mapping.Count @>


  [<Fact>]
  let ``model mapping called exactly twice on update when new model is equal`` () =
    let name = ""
    let model = 0
    let mapping = InvokeTester id
    let binding =
      name
      |> Binding.TwoWay.id<int>
      |> Binding.addLazy (=)
      |> Binding.addLazy (=)
      |> Binding.mapModel mapping.Fn
    let vm = TestVm(model, binding)
    mapping.Reset ()

    vm.UpdateModel model

    test <@ 2 = mapping.Count @>


  [<Fact>]
  let ``model mapping called exactly twice on update when new model is unequal`` () =
    let name = ""
    let initialModel = 0
    let newModel = 1
    let mapping = InvokeTester id
    let binding =
      name
      |> Binding.TwoWay.id<int>
      |> Binding.addLazy (=)
      |> Binding.addLazy (=)
      |> Binding.mapModel mapping.Fn
    let vm = TestVm(initialModel, binding)
    mapping.Reset ()

    vm.UpdateModel newModel

    test <@ 2 = mapping.Count @>



module AlterMsgStream =

  [<Fact>]
  let ``message stream alteration only invoked once when set called twice`` () =
    let name = ""
    let model = 0
    let get _ = ""
    let set _ _ = ""
    let alteration = InvokeTester id
    let binding =
      twoWay get set name
      |> Binding.alterMsgStream alteration.Fn
    let vm = TestVm(model, binding)

    vm.Set name ()
    vm.Set name ()

    test <@ 1 = alteration.Count @>
