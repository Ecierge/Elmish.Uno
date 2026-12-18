module Elmish.Uno.Tests.StaticViewModelTests

open System
open System.Collections
open System.Collections.Concurrent
open System.Collections.Generic
open System.Collections.ObjectModel
open System.Collections.Specialized
open System.ComponentModel
open System.Runtime.CompilerServices
open System.Windows.Input

open Xunit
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

/// Counts the events of a view model by property name.
type internal EventCounter(vm: obj) =
  let pcTriggers = ConcurrentDictionary<string, int>()
  let ecTriggers = ConcurrentDictionary<string, int>()

  do
    (vm :?> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
      pcTriggers.AddOrUpdate(e.PropertyName |> nonNull, 1, (fun _ count -> count + 1)) |> ignore
    )

    (vm :?> INotifyDataErrorInfo).ErrorsChanged.Add (fun e ->
      ecTriggers.AddOrUpdate(e.PropertyName |> nonNull, 1, (fun _ count -> count + 1)) |> ignore
    )

  member _.NumPcTriggersFor propName =
    pcTriggers.TryGetValue propName |> snd

  member _.NumEcTriggersFor propName =
    ecTriggers.TryGetValue propName |> snd

/// A static view model with two validated bindings, each read through its own property as an application view model does.
type internal ValidatedVm(model: ValidityPair) =
  inherit ViewModelBase<ValidityPair, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  static member ErrorsOfFirst pair = Validity.errors pair.First
  static member ErrorsOfSecond pair = Validity.errors pair.Second

  member vm.First = vm.Get (Binding.OneWayT.id "First" |> Binding.addValidation ValidatedVm.ErrorsOfFirst)
  member vm.Second = vm.Get (Binding.OneWayT.id "Second" |> Binding.addValidation ValidatedVm.ErrorsOfSecond)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// A static view model whose property has two validations and laziness between them, like an input that shows its own errors and those of a server.
type internal TwiceValidatedVm(model: ValidityPair) =
  inherit ViewModelBase<ValidityPair, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  /// The first validation of the model is the inner one and the second is the outer one.
  member vm.Value =
    vm.Get(
      Binding.OneWayT.id "Value"
      |> Binding.addValidation ValidatedVm.ErrorsOfFirst
      |> Binding.addLazy refEq
      |> Binding.addValidation ValidatedVm.ErrorsOfSecond)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// A static view model whose property has two validations with nothing between them.
type internal DirectlyTwiceValidatedVm(model: ValidityPair) =
  inherit ViewModelBase<ValidityPair, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  /// The first validation of the model is the inner one and the second is the outer one.
  member vm.Value =
    vm.Get(
      Binding.OneWayT.id "Value"
      |> Binding.addValidation ValidatedVm.ErrorsOfFirst
      |> Binding.addValidation ValidatedVm.ErrorsOfSecond)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// A static view model whose binding factory reads the property that it creates the binding for, once.
type internal ReentrantVm(model: Validity) =
  inherit ViewModelBase<Validity, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  let mutable reentered = false

  member vm.Value : Validity =
    vm.Get("Value") (fun name ->
      if not reentered then
        reentered <- true
        vm.Value |> ignore
      Binding.OneWayT.id name |> Binding.addValidation Validity.errors)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model that overrides <see cref="ViewModelBase.HasErrors"/> to add a condition that the model does not hold.
/// </summary>
type internal OverridingVm(model: int) =
  inherit ViewModelBase<int, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  member val Forced = false with get, set

  override vm.HasErrors = base.HasErrors || vm.Forced

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// A static child view model that has errors while its model is invalid.
type internal ChildVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Value = vm.Get (Binding.OneWayT.id "Value" |> Binding.addValidation Validity.errors)

/// <summary>
/// A static view model whose child has the model of its parent, and the errors of the child count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal ParentVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Child = vm.Get (Binding.SubModelT.req ChildVm "Child" |> Binding.addSubModelErrors)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model whose child exists while the model has a value, and the errors of the child count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal OptionalParentVm(args: ViewModelArgs<Validity voption, string>) =
  inherit ViewModelBase<Validity voption, string>(args)

  member vm.Child = vm.Get (Binding.SubModelT.vopt ChildVm "Child" |> Binding.addSubModelErrors)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model whose child has a child of its own, and the errors of the child count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal GrandparentVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Parent = vm.Get (Binding.SubModelT.req ParentVm "Parent" |> Binding.addSubModelErrors)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// A static view model with a rule across both ends of its period, registered in the constructor.
type internal PeriodVm(model: Period) as vm =
  inherit ViewModelBase<Period, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  do vm.AddEntityValidation Period.errors

  member vm.Start = vm.Get (Binding.OneWayT.id "Start" |> Binding.mapModel (fun (period: Period) -> period.Start))

  member vm.AddAgain () = vm.AddEntityValidation Period.errors

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model that registers its rule in the constructor. A subclass of it overrides <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal RuleBaseVm(model: Validity) as vm =
  inherit ViewModelBase<Validity, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  do vm.AddEntityValidation Validity.errors

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A subclass whose override of <see cref="ViewModelBase.HasErrors"/> reads a field, which is not set yet while the base class is being constructed.
/// </summary>
type internal DerivedRuleVm(model: Validity) =
  inherit RuleBaseVm(model)

  let forced = ref false

  override _.HasErrors = base.HasErrors || forced.Value

/// <summary>
/// A static view model whose <see cref="ViewModelBase.HasErrors"/> adds a rule on the model, so that it can be <see langword="true"/> before anything announced it.
/// </summary>
type internal RuleOverridingVm(model: Validity) =
  inherit ViewModelBase<Validity, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  override vm.HasErrors = base.HasErrors || (vm :> IViewModel<Validity, string>).CurrentModel <> Valid

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model whose override of <see cref="ViewModelBase.HasErrors"/> reads a validated binding of the same name,
/// and that can switch its rule off.
/// </summary>
type internal BoundOverridingVm(model: Validity) =
  inherit ViewModelBase<Validity, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  member val Enabled = true with get, set

  override vm.HasErrors =
    vm.Get("HasErrors") (Binding.OneWayT.id >> Binding.mapModel (fun m -> m <> Valid) >> Binding.addValidation Validity.errors)
    && vm.Enabled

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// A static child view model whose errors are not in its model, and that announces them as a change of all properties.
type internal ForcedChildVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member val Forced = false with get, set

  override vm.HasErrors = base.HasErrors || vm.Forced

  member vm.Force () =
    vm.Forced <- true
    vm.NotifyPropertyChanged ""

/// A static view model whose child announces its errors as a change of all properties.
type internal ForcedParentVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Child = vm.Get (Binding.SubModelT.req ForcedChildVm "Child" |> Binding.addSubModelErrors)

/// <summary>
/// A static view model whose child view models are in one collection that the factory makes, and their errors count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal CollectionParentVm(args: ViewModelArgs<Validity, string>, createChildren: ViewModelArgs<Validity, string> -> seq<ChildVm>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Children = vm.Get (Binding.SubModelT.seq createChildren "Children" |> Binding.addSubModelErrors)

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// The model of a view model that has a rule of its own and a child
type internal OwnAndChildModel = { Own: Validity; Child: Validity }

/// <summary>
/// A static view model with a validated binding of its own and a child whose errors count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal ParentWithOwnRuleVm(args: ViewModelArgs<OwnAndChildModel, string>) =
  inherit ViewModelBase<OwnAndChildModel, string>(args)

  static member OwnBinding : Binding<OwnAndChildModel, string, Validity> =
    Binding.OneWayT.id "Own"
    |> Binding.addValidation Validity.errors
    |> Binding.mapModel (fun (m: OwnAndChildModel) -> m.Own)

  static member ChildBinding : Binding<OwnAndChildModel, string, ChildVm> =
    Binding.SubModelT.req ChildVm "Child"
    |> Binding.mapModel (fun (m: OwnAndChildModel) -> m.Child)
    |> Binding.addSubModelErrors

  member vm.Own = vm.Get ParentWithOwnRuleVm.OwnBinding

  member vm.Child = vm.Get ParentWithOwnRuleVm.ChildBinding

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A child view model that is not a <see cref="ViewModelBase"/> and announces its errors through <see cref="INotifyDataErrorInfo.ErrorsChanged"/> only.
/// </summary>
type internal OwnChildVm(args: ViewModelArgs<Validity, string>) =
  let errorsChanged = DelegateEvent<EventHandler<DataErrorsChangedEventArgs>>()
  let mutable errors : string list = []

  member vm.SetErrors (value: string list) =
    errors <- value
    errorsChanged.Trigger [| box vm; box (DataErrorsChangedEventArgs "Value") |]

  interface IViewModel<Validity, string> with
    member _.CurrentModel = args.initialModel
    member _.UpdateModel _ = ()

  interface INotifyDataErrorInfo with
    [<CLIEvent>]
    member _.ErrorsChanged = errorsChanged.Publish
    member _.HasErrors = not errors.IsEmpty
    member _.GetErrors _ = errors :> IEnumerable

/// <summary>
/// A static view model whose child is not a <see cref="ViewModelBase"/>, and the errors of the child count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal OwnChildParentVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Child = vm.Get (Binding.SubModelT.req OwnChildVm "Child" |> Binding.addSubModelErrors)

/// <summary>
/// A static child view model whose override of <see cref="ViewModelBase.HasErrors"/> reads a validated binding of another child,
/// so reading its errors can change the errors of that one.
/// </summary>
type internal ReadingChildVm(args: ViewModelArgs<Validity, string>, sibling: unit -> ChildVm) =
  inherit ViewModelBase<Validity, string>(args)

  override _.HasErrors =
    (sibling ()).Value |> ignore
    base.HasErrors

/// <summary>
/// A static view model with two children that count in <see cref="ViewModelBase.HasErrors"/>, and the second one reads the first.
/// </summary>
type internal SiblingsVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.First = vm.Get (Binding.SubModelT.req ChildVm "First" |> Binding.addSubModelErrors)

  member vm.Second =
    vm.Get (
      Binding.SubModelT.req (fun childArgs -> ReadingChildVm(childArgs, fun () -> vm.First)) "Second"
      |> Binding.addSubModelErrors)

/// <summary>
/// A child view model that is not a <see cref="ViewModelBase"/>, that the factory hands out again and again,
/// and that counts how often its <see cref="INotifyDataErrorInfo.HasErrors"/> is read.
/// </summary>
type internal KeptChildVm() =
  // Lists and not events, so that a test can count the handlers
  let propertyChangedHandlers = ResizeArray<PropertyChangedEventHandler>()
  let errorsChangedHandlers = ResizeArray<EventHandler<DataErrorsChangedEventArgs>>()

  member val HasErrorsReads = 0 with get, set

  member _.PropertyChangedHandlerCount = propertyChangedHandlers.Count
  member _.ErrorsChangedHandlerCount = errorsChangedHandlers.Count

  member vm.RaisePropertyChanged (name: string) =
    for handler in propertyChangedHandlers.ToArray () do
      handler.Invoke (vm, PropertyChangedEventArgs name)

  member vm.RaiseErrorsChanged (name: string) =
    for handler in errorsChangedHandlers.ToArray () do
      handler.Invoke (vm, DataErrorsChangedEventArgs name)

  interface IViewModel<Validity, string> with
    member _.CurrentModel = Valid
    member _.UpdateModel _ = ()

  interface INotifyPropertyChanged with
    [<CLIEvent>]
    member _.PropertyChanged =
      { new IDelegateEvent<PropertyChangedEventHandler> with
          member _.AddHandler handler = propertyChangedHandlers.Add handler
          member _.RemoveHandler handler = propertyChangedHandlers.Remove handler |> ignore }

  interface INotifyDataErrorInfo with
    [<CLIEvent>]
    member _.ErrorsChanged =
      { new IDelegateEvent<EventHandler<DataErrorsChangedEventArgs>> with
          member _.AddHandler handler = errorsChangedHandlers.Add handler
          member _.RemoveHandler handler = errorsChangedHandlers.Remove handler |> ignore }
    member vm.HasErrors =
      vm.HasErrorsReads <- vm.HasErrorsReads + 1
      false
    member _.GetErrors _ = Seq.empty<string> :> IEnumerable

/// <summary>
/// A static view model whose child is kept outside of it, and the errors of the child count in <see cref="ViewModelBase.HasErrors"/>.
/// </summary>
type internal KeptChildParentVm(args: ViewModelArgs<Validity, string>, child: KeptChildVm) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Child = vm.Get (Binding.SubModelT.req (fun _ -> child) "Child" |> Binding.addSubModelErrors)

/// <summary>
/// A static view model whose child is a <see cref="ViewModelBase"/> that the test made and can update by itself.
/// </summary>
type internal BuiltInChildParentVm(args: ViewModelArgs<Validity, string>, child: BoundOverridingVm) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Child = vm.Get (Binding.SubModelT.req (fun _ -> child) "Child" |> Binding.addSubModelErrors)

/// <summary>
/// A static view model whose predicate of counted errors reads a validated binding of its own while the model is invalid,
/// so evaluating the predicate can register that binding.
/// </summary>
type internal PredicateReadingVm(args: ViewModelArgs<Validity, string>) =
  inherit ViewModelBase<Validity, string>(args)

  member vm.Own = vm.Get (Binding.OneWayT.id "Own" |> Binding.addValidation Validity.errors)

  member vm.Child =
    vm.Get (
      Binding.SubModelT.req ChildVm "Child"
      |> Binding.addSubModelErrorsWhen (fun model ->
        if model <> Valid then
          vm.Own |> ignore
        true))

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model whose own errors give way to those of its child: the predicate counts the child
/// while the own value is valid, and then it reads a property that nothing has read before.
/// </summary>
type internal HandoverVm(args: ViewModelArgs<ValidityPair, string>) =
  inherit ViewModelBase<ValidityPair, string>(args)

  member vm.Own =
    vm.Get (Binding.OneWayT.id "Own" |> Binding.addValidation (fun (pair: ValidityPair) -> Validity.errors pair.First))

  member vm.Other = vm.Get (Binding.OneWayT.id "Other")

  member vm.Child =
    vm.Get (
      Binding.SubModelT.req ChildVm "Child"
      |> Binding.mapModel (fun (pair: ValidityPair) -> pair.Second)
      |> Binding.addSubModelErrorsWhen (fun pair ->
        let counts = pair.First = Valid
        if counts then
          vm.Other |> ignore
        counts))

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// A static view model that registers its rule in the constructor, and whose override of <see cref="ViewModelBase.HasErrors"/>
/// hides the errors until it is switched on.
/// </summary>
type internal SwitchedRuleVm(model: Validity) as vm =
  inherit ViewModelBase<Validity, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  do vm.AddEntityValidation Validity.errors

  member val IsOn = false with get, set

  override vm.HasErrors = vm.IsOn && base.HasErrors

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

/// <summary>
/// The same view model, but it registers its rule when it is asked to, which can be after a listener subscribed.
/// </summary>
type internal LateRuleVm(model: Validity) =
  inherit ViewModelBase<Validity, string>({ initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none })

  member val IsOn = false with get, set

  override vm.HasErrors = vm.IsOn && base.HasErrors

  member vm.Register () = vm.AddEntityValidation Validity.errors

  member vm.UpdateModel m = IViewModel.updateModel (vm, m)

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


  /// The getter passes no name, so its binding has the name of the property.
  [<Property>]
  let ``when Get is called without a name, must bind the name of the calling property`` (m1: int) (m2: int) =
    let vm = CallerNamedVm(m1, ignore)
    let changed = ResizeArray<string>()
    (vm :> INotifyPropertyChanged).PropertyChanged.Add (fun e -> changed.Add (nonNull e.PropertyName))

    test <@ vm.Number = m1 @>

    vm.UpdateModel m2

    test <@ vm.Number = m2 @>
    Assert.Equal<string> ([ nameof vm.Number ], changed)


  /// The setter passes no name either.
  [<Property>]
  let ``when Set is called without a name, must dispatch the value`` (m: int) (value: int) =
    let dispatched = ResizeArray<int>()
    let vm = CallerNamedVm(m, dispatched.Add)

    vm.Number <- value

    Assert.Equal<int> ([ value ], dispatched)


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

module Validation =

  /// <summary>
  /// A <see cref="ViewModelBase"/> registers a binding on the first read of its property. A listener has seen no errors
  /// until then, so the registration must announce them.
  /// </summary>
  [<Fact>]
  let ``when a validated binding that has errors is first retrieved, must trigger EC for it and PC on HasErrors once`` () =
    let vm = ValidatedVm({ First = Invalid "first"; Second = Invalid "second" })
    let events = EventCounter vm
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors = false @> // nothing is registered yet

    let _ = vm.First

    test <@ vm'.HasErrors @>
    test <@ events.NumEcTriggersFor "First" = 1 @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// A binding without errors changes nothing that a listener can see, so its registration is silent.
  [<Fact>]
  let ``when a validated binding that has no errors is first retrieved, must trigger neither EC nor PC on HasErrors`` () =
    let vm = ValidatedVm({ First = Valid; Second = Valid })
    let events = EventCounter vm

    let _ = vm.First

    test <@ (vm :> INotifyDataErrorInfo).HasErrors = false @>
    test <@ events.NumEcTriggersFor "First" = 0 @>
    test <@ events.NumPcTriggersFor "HasErrors" = 0 @>


  [<Fact>]
  let ``when only the inner of two validations fails, must have errors and return the error of that validation`` () =
    let vm = TwiceValidatedVm({ First = Invalid "inner"; Second = Valid })
    let _ = vm.Value
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors @>
    test <@ vm'.GetErrors "Value" |> Seq.cast<string> |> Seq.toList = [ "inner" ] @>


  [<Fact>]
  let ``when an error moves from one validation to the other, must not trigger EC`` () =
    let vm = DirectlyTwiceValidatedVm({ First = Invalid "wrong"; Second = Valid }) // the inner one fails
    let _ = vm.Value
    let events = EventCounter vm

    vm.UpdateModel { First = Valid; Second = Invalid "wrong" } // the outer one fails with the same error

    test <@ events.NumEcTriggersFor "Value" = 0 @>
    test <@ (vm :> INotifyDataErrorInfo).GetErrors "Value" |> Seq.cast<string> |> Seq.toList = [ "wrong" ] @>


  /// An error that both validations find at once is one change of the errors of the property.
  [<Fact>]
  let ``when model is updated, must trigger EC once per change of the errors of two validations`` () =
    let vm = TwiceValidatedVm({ First = Valid; Second = Valid })
    let _ = vm.Value
    let events = EventCounter vm
    let vm' = vm :> INotifyDataErrorInfo
    let errors () = vm'.GetErrors "Value" |> Seq.cast<string> |> Seq.toList

    vm.UpdateModel { First = Invalid "inner"; Second = Invalid "outer" } // both validations fail

    test <@ errors () = [ "inner"; "outer" ] @>
    test <@ events.NumEcTriggersFor "Value" = 1 @>

    vm.UpdateModel { First = Valid; Second = Invalid "outer" } // the outer one fails

    test <@ errors () = [ "outer" ] @>
    test <@ events.NumEcTriggersFor "Value" = 2 @>

    vm.UpdateModel { First = Invalid "inner"; Second = Valid } // the inner one fails

    test <@ errors () = [ "inner" ] @>
    test <@ events.NumEcTriggersFor "Value" = 3 @>

    vm.UpdateModel { First = Invalid "inner"; Second = Valid } // the same errors in a new model, which the laziness lets through

    test <@ events.NumEcTriggersFor "Value" = 3 @>

    vm.UpdateModel { First = Valid; Second = Valid }

    test <@ vm'.HasErrors = false @>
    test <@ errors () = [] @>
    test <@ events.NumEcTriggersFor "Value" = 4 @>


  /// <summary>
  /// Every property has errors of its own, but <see cref="INotifyDataErrorInfo.HasErrors"/> is one value
  /// for the whole view model, and the second binding with errors does not change it.
  /// </summary>
  [<Fact>]
  let ``when a second validated binding that has errors is retrieved, must trigger EC for it but PC on HasErrors only once`` () =
    let vm = ValidatedVm({ First = Invalid "first"; Second = Invalid "second" })
    let events = EventCounter vm

    let _ = vm.First
    let _ = vm.Second

    test <@ events.NumEcTriggersFor "First" = 1 @>
    test <@ events.NumEcTriggersFor "Second" = 1 @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// A view reads a property many times, and only the first read registers its binding.
  [<Fact>]
  let ``when a registered binding is retrieved again, must trigger nothing`` () =
    let vm = ValidatedVm({ First = Invalid "first"; Second = Invalid "second" })
    let _ = vm.First
    let events = EventCounter vm

    let _ = vm.First

    test <@ events.NumEcTriggersFor "First" = 0 @>
    test <@ events.NumPcTriggersFor "HasErrors" = 0 @>


  /// <summary>
  /// An update can leave <see cref="INotifyDataErrorInfo.HasErrors"/> as it was. Only a change of the value is announced.
  /// </summary>
  [<Fact>]
  let ``when model is updated, must trigger PC on HasErrors once per change of its value`` () =
    let vm = ValidatedVm({ First = Valid; Second = Valid })
    let _ = vm.First
    let _ = vm.Second
    let events = EventCounter vm
    let vm' = vm :> INotifyDataErrorInfo

    vm.UpdateModel { First = Invalid "first"; Second = Valid } // First gets errors

    test <@ vm'.HasErrors @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>

    vm.UpdateModel { First = Invalid "first"; Second = Valid } // still has the same errors

    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>

    vm.UpdateModel { First = Valid; Second = Valid } // errors gone

    test <@ vm'.HasErrors = false @>
    test <@ events.NumPcTriggersFor "HasErrors" = 2 @>


  /// <summary>
  /// XAML reads <see cref="INotifyDataErrorInfo.HasErrors"/> and not the virtual property of the class,
  /// so the interface member has to call the override.
  /// </summary>
  [<Fact>]
  let ``when HasErrors is overridden, INotifyDataErrorInfo.HasErrors must return the overriding value`` () =
    let vm = OverridingVm(1)
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors = false @>

    vm.Forced <- true

    test <@ vm'.HasErrors @>
    test <@ vm'.HasErrors = vm.HasErrors @>


  /// <summary>
  /// The view model cannot see when the value of an override changes by itself,
  /// so it reads <see cref="ViewModelBase.HasErrors"/> again after each update of the model.
  /// </summary>
  [<Fact>]
  let ``when the overriding value of HasErrors changes, must trigger PC on HasErrors once after model is updated`` () =
    let vm = OverridingVm(1)
    let events = EventCounter vm

    vm.Forced <- true
    vm.UpdateModel 2

    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>

    vm.UpdateModel 3

    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// <summary>
  /// A subclass can announce a change of its override with <see cref="ViewModelBase.NotifyPropertyChanged"/>.
  /// A listener reads the value then, so the next update of the model has to compare with that value.
  /// The empty name stands for all properties, so it announces <see cref="ViewModelBase.HasErrors"/> too.
  /// </summary>
  [<Theory>]
  [<InlineData("HasErrors")>]
  [<InlineData("")>]
  let ``when a subclass announces HasErrors itself, must compare with the announced value after model is updated`` (name: string) =
    let vm = OverridingVm(1)
    vm.Forced <- true
    vm.NotifyPropertyChanged name
    let events = EventCounter vm

    vm.UpdateModel 2

    test <@ events.NumPcTriggersFor "HasErrors" = 0 @>

    vm.Forced <- false
    vm.UpdateModel 3

    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// The call reads the value, and the first read registers the binding of the override, which announces the value already.
  [<Fact>]
  let ``when announcing HasErrors registers the binding that the override reads, must trigger PC on HasErrors once`` () =
    let vm = BoundOverridingVm(Invalid "wrong")
    let events = EventCounter vm

    vm.NotifyPropertyChanged "HasErrors"

    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// <summary>
  /// XAML reads <see cref="INotifyDataErrorInfo.HasErrors"/> often, so a read must not allocate,
  /// neither with errors nor without them.
  /// </summary>
  [<Theory>]
  [<InlineData(true)>]
  [<InlineData(false)>]
  let ``HasErrors must not allocate`` (hasErrors: bool) =
    let validity = if hasErrors then Invalid "wrong" else Valid
    let vm = ValidatedVm({ First = validity; Second = validity })
    vm.First |> ignore
    vm.Second |> ignore
    let vm' = vm :> INotifyDataErrorInfo

    let allocated = allocatedBytes (fun () -> for _ in 1 .. 1000 do vm'.HasErrors |> ignore)

    test <@ vm'.HasErrors = hasErrors @>
    test <@ allocated = 0L @>


  /// <summary>
  /// The constructor of the base class cannot call the override, so it records <see langword="false"/>
  /// although a listener reads <see langword="true"/>. An update therefore also compares with the value
  /// that the override had before the update.
  /// </summary>
  [<Fact>]
  let ``when the overriding value of HasErrors is true from the start and an update makes it false, must trigger PC on HasErrors once`` () =
    let vm = RuleOverridingVm(Invalid "wrong")
    let events = EventCounter vm
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors @>

    vm.UpdateModel Valid

    test <@ vm'.HasErrors = false @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// <summary>
  /// A view can read a property for the first time while it handles a change that an update raises.
  /// That registration announces <see cref="INotifyDataErrorInfo.HasErrors"/>,
  /// and the end of the update must not announce the same change again.
  /// </summary>
  [<Theory>]
  [<InlineData(true)>] // the registration brings errors
  [<InlineData(false)>] // the update removes the errors
  let ``when a binding is registered during an update, must trigger PC on HasErrors once per change`` (registrationBringsErrors: bool) =
    let valid = { First = Valid; Second = Valid }
    let initial, updated =
      if registrationBringsErrors
      then valid, { First = Valid; Second = Invalid "second" }
      else { First = Invalid "first"; Second = Valid }, valid
    let vm = ValidatedVm(initial)
    vm.First |> ignore
    let events = EventCounter vm
    (vm :> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
      if e.PropertyName = "First" then vm.Second |> ignore) // a view reads another property when this one changes

    vm.UpdateModel updated

    test <@ (vm :> INotifyDataErrorInfo).HasErrors = registrationBringsErrors @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// <summary>
  /// A binding factory can read the property that it creates the binding for, and the nested read registers it.
  /// <see cref="INotifyDataErrorInfo.HasErrors"/> must not keep the errors of a second registration of that binding.
  /// </summary>
  [<Fact>]
  let ``when a binding factory reads its own property, HasErrors must follow GetErrors`` () =
    let vm = ReentrantVm(Invalid "wrong")
    let vm' = vm :> INotifyDataErrorInfo
    vm.Value |> ignore

    test <@ vm'.HasErrors @>

    vm.UpdateModel Valid

    test <@ vm'.GetErrors "Value" |> Seq.cast<obj> |> Seq.isEmpty @>
    test <@ vm'.HasErrors = false @>


  /// An update announces every binding, so the one that the override reads announces its value already.
  [<Fact>]
  let ``when the override reads a binding named HasErrors, must trigger PC on HasErrors once per change`` () =
    let vm = BoundOverridingVm(Valid)
    let vm' = vm :> INotifyDataErrorInfo
    vm'.HasErrors |> ignore // registers the binding
    let events = EventCounter vm

    vm.UpdateModel (Invalid "wrong")

    test <@ vm'.HasErrors @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// <summary>
  /// A handler of an earlier event can change what the override returns, so only the value at the end of an update
  /// tells whether <see cref="INotifyDataErrorInfo.HasErrors"/> changed.
  /// </summary>
  [<Fact>]
  let ``when a handler changes the overriding value of HasErrors back during an update, must not trigger PC on HasErrors`` () =
    let vm = BoundOverridingVm(Valid)
    let vm' = vm :> INotifyDataErrorInfo
    vm'.HasErrors |> ignore // registers the binding
    let events = EventCounter vm
    vm'.ErrorsChanged.Add (fun _ -> vm.Enabled <- false) // the update raises ErrorsChanged before PropertyChanged

    vm.UpdateModel (Invalid "wrong")

    test <@ vm'.HasErrors = false @>
    test <@ events.NumPcTriggersFor "HasErrors" = 0 @>


module SubModelErrors =

  open FSharp.Interop.Dynamic

  let private args (model: 'model) : ViewModelArgs<'model, string> =
    { initialModel = model; dispatch = ignore; loggingArgs = LoggingViewModelArgs.none }

  let private hasErrors (vm: obj) = (vm :?> INotifyDataErrorInfo).HasErrors

  /// <summary>
  /// The kinds of collection that the factory of <see cref="Binding.SubModelT.seq"/> can return
  /// </summary>
  type CollectionKind =
    | Array = 0
    | List = 1
    | ObservableCollection = 2
    | HashSet = 3

  let private twoChildren (kind: CollectionKind) (childArgs: ViewModelArgs<Validity, string>) : seq<ChildVm> =
    let vms = [| ChildVm childArgs; ChildVm childArgs |]
    match kind with
    // The array itself and not Seq.ofArray, which returns a lazy sequence over the array
    | CollectionKind.Array -> vms
    | CollectionKind.List -> List.ofArray vms
    | CollectionKind.ObservableCollection -> ObservableCollection vms
    | CollectionKind.HashSet -> HashSet vms
    | _ -> invalidArg (nameof kind) $"Unknown kind of collection: {kind}"


  /// A static child registers its binding on the first read of its property, without any update of the parent.
  /// The parent hears of it only because it listens to the child.
  [<Fact>]
  let ``when a child registers a validated binding on its first read, the parent must trigger PC on HasErrors once`` () =
    let parent = ParentVm(args (Invalid "wrong"))
    let child = parent.Child // the child has not registered its binding yet
    let announced = hasErrorsAnnouncements parent

    // The model is invalid, but the child validates it only once its binding is registered
    test <@ hasErrors parent = false @>

    child.Value |> ignore

    test <@ hasErrors child @>
    test <@ hasErrors parent @>
    Assert.Equal<bool> ([ true ], announced)


  /// <summary>
  /// During an update the parent ignores the notifications of its children and compares
  /// <see cref="INotifyDataErrorInfo.HasErrors"/> once at the end, so one change is announced once.
  /// </summary>
  [<Fact>]
  let ``when the model is updated and the child gets and loses errors, the parent must trigger PC on HasErrors once per change`` () =
    let parent = ParentVm(args Valid)
    let child = parent.Child
    child.Value |> ignore
    let announced = hasErrorsAnnouncements parent

    test <@ hasErrors parent = false @>

    parent.UpdateModel (Invalid "wrong") // the child gets errors while the parent is updating, and its own PC must not count twice

    test <@ hasErrors parent @>

    parent.UpdateModel (Invalid "still wrong")
    parent.UpdateModel Valid

    test <@ hasErrors parent = false @>
    // Nothing for the second update: the error of the child changed, but not whether there is one
    Assert.Equal<bool> ([ true; false ], announced)


  /// An optional child can appear long after the parent registered its binding. The parent must listen to that child too.
  [<Fact>]
  let ``when a child that was created after the registration registers a validated binding, the parent must trigger PC on HasErrors once`` () =
    let parent = OptionalParentVm(args ValueNone)

    // Registers the binding, and there is no child yet
    test <@ isNull (withNull parent.Child) @>

    parent.UpdateModel (ValueSome (Invalid "wrong")) // the child appears
    let child = parent.Child
    let announced = hasErrorsAnnouncements parent

    test <@ hasErrors parent = false @> // the child has not registered its binding yet

    child.Value |> ignore

    test <@ hasErrors parent @>
    Assert.Equal<bool> ([ true ], announced)


  /// The child of a window or a dialog can register its binding when its content is shown, after the update that opened it.
  [<Theory>]
  [<InlineData(WindowKind.Window)>]
  [<InlineData(WindowKind.Dialog)>]
  let ``window or dialog: when the child registers a validated binding after it was opened, the parent must trigger PC on HasErrors once`` (kind: WindowKind) =
    let parent = DynamicViewModel<Validity voption, string>(args ValueNone, [ windowChild kind ChildVm "Child" |> Binding.addSubModelErrors ])
    let child = openWithoutShowing parent "Child" (Invalid "wrong") :?> ChildVm
    IViewModel.updateModel (parent, ValueSome (Invalid "wrong"))
    let announced = hasErrorsAnnouncements parent

    test <@ hasErrors parent = false @> // the child has not registered its binding yet

    child.Value |> ignore

    test <@ hasErrors parent @>
    Assert.Equal<bool> ([ true ], announced)


  /// <summary>
  /// Every level announces its own <see cref="INotifyDataErrorInfo.HasErrors"/>, so a change in a grandchild reaches the root.
  /// </summary>
  [<Fact>]
  let ``when a grandchild registers a validated binding on its first read, the root must trigger PC on HasErrors once`` () =
    let root = GrandparentVm(args (Invalid "wrong"))
    let child = root.Parent.Child
    let announced = hasErrorsAnnouncements root

    test <@ hasErrors root = false @> // the grandchild has not registered its binding yet

    child.Value |> ignore

    test <@ hasErrors root @>
    Assert.Equal<bool> ([ true ], announced)


  /// An update of the root goes down through every level, and the root still announces the change only once.
  [<Fact>]
  let ``when the model is updated and the grandchild gets errors, the root must trigger PC on HasErrors once`` () =
    let root = GrandparentVm(args Valid)
    let parent = root.Parent
    let child = parent.Child
    child.Value |> ignore
    let announced = hasErrorsAnnouncements root

    root.UpdateModel (Invalid "wrong")

    test <@ hasErrors child @>
    test <@ hasErrors parent @>
    test <@ hasErrors root @>
    Assert.Equal<bool> ([ true ], announced)


  /// <summary>
  /// <see cref="Binding.SubModelT.seq"/> creates one collection of view models, and the parent must listen
  /// to every one of them, whatever kind of collection the factory returns.
  /// </summary>
  [<Theory>]
  [<InlineData(CollectionKind.Array)>]
  [<InlineData(CollectionKind.List)>]
  [<InlineData(CollectionKind.ObservableCollection)>]
  [<InlineData(CollectionKind.HashSet)>]
  let ``SubModelT.seq: when a view model of the collection registers a validated binding on its first read, the parent must trigger PC on HasErrors once`` (kind: CollectionKind) =
    let parent = CollectionParentVm(args (Invalid "wrong"), twoChildren kind)
    let children = parent.Children |> Seq.toArray // the view models have not registered their bindings yet
    let announced = hasErrorsAnnouncements parent

    test <@ hasErrors parent = false @>

    (Array.last children).Value |> ignore // the last one, so listening to the first only would not be enough

    test <@ hasErrors parent @>
    Assert.Equal<bool> ([ true ], announced)


  /// <summary>
  /// Both view models change in one update. The parent announces one change of
  /// <see cref="INotifyDataErrorInfo.HasErrors"/>, not one for each view model.
  /// </summary>
  [<Fact>]
  let ``SubModelT.seq: when the model is updated and the view models of the collection get and lose errors, the parent must trigger PC on HasErrors once per change`` () =
    let parent = CollectionParentVm(args Valid, twoChildren CollectionKind.Array)
    for child in parent.Children do
      child.Value |> ignore // the first read registers the validated binding
    let announced = hasErrorsAnnouncements parent

    parent.UpdateModel (Invalid "wrong")
    parent.UpdateModel Valid

    // Both children changed in each update, and the parent announced each change once
    Assert.Equal<bool> ([ true; false ], announced)


  /// Reading a lazy sequence can create view models that nothing else sees, so the parent does not read it and says why in the log.
  [<Fact>]
  let ``SubModelT.seq: a lazy sequence must not be read, and an error must be logged`` () =
    let logger = ErrorLogger()
    let created = ref 0
    let createChildren childArgs =
      Seq.init 2 (fun _ ->
        created.Value <- created.Value + 1
        ChildVm childArgs)
    let loggingArgs = { LoggingViewModelArgs.none with log = logger }
    let parent = CollectionParentVm({ args (Invalid "wrong") with loggingArgs = loggingArgs }, createChildren)

    parent.Children |> ignore
    hasErrors parent |> ignore

    // The factory of the sequence did not run: reading it would create view models that nothing else sees
    test <@ created.Value = 0 @>
    // One message for the binding and not one for each read; it names the binding, so that the application can find it
    let error = Assert.Single logger.Errors
    test <@ error.Contains "Children" @>


  /// <summary>
  /// Arrays, F# lists and <see cref="ObservableCollection{T}"/> are read without an enumerator, which would
  /// allocate on every read. A <see cref="HashSet{T}"/> has no index, so it is not in this test.
  /// </summary>
  [<Theory>]
  [<InlineData(CollectionKind.Array)>]
  [<InlineData(CollectionKind.List)>]
  [<InlineData(CollectionKind.ObservableCollection)>]
  let ``SubModelT.seq: HasErrors with a counted collection must not allocate`` (kind: CollectionKind) =
    let parent = CollectionParentVm(args (Invalid "wrong"), twoChildren kind)
    for child in parent.Children do
      child.Value |> ignore
    let parent' = parent :> INotifyDataErrorInfo

    let allocated = allocatedBytes (fun () -> for _ in 1 .. 1000 do parent'.HasErrors |> ignore)

    test <@ parent'.HasErrors @> // the measured reads went through the view models and found their errors
    test <@ allocated = 0L @>


  /// <summary>
  /// <see cref="INotifyPropertyChanged.PropertyChanged"/> with an empty name means that every property changed,
  /// and <see cref="INotifyDataErrorInfo.HasErrors"/> is one of them.
  /// </summary>
  [<Fact>]
  let ``when a child announces that all its properties changed, the parent must read its HasErrors again`` () =
    let parent = ForcedParentVm(args Valid)
    let child = parent.Child
    let announced = hasErrorsAnnouncements parent

    child.Force ()

    test <@ hasErrors parent @>
    Assert.Equal<bool> ([ true ], announced)


  /// <summary>
  /// A view that hears of a new <see cref="INotifyDataErrorInfo.HasErrors"/> can read a child for the first time at once.
  /// The parent must listen to its children again by then, or it misses the errors that this read brings.
  /// </summary>
  [<Fact>]
  let ``when a listener of the announcement of HasErrors makes a child change, the parent must trigger PC on HasErrors again`` () =
    let parent = ParentWithOwnRuleVm(args { Own = Invalid "wrong"; Child = Valid })
    parent.Own |> ignore
    let child = parent.Child // the child has not registered its binding yet
    let announced = hasErrorsAnnouncements parent
    // As a view does: it shows the child once the parent has no errors, and reads it for the first time
    (parent :> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
      if e.PropertyName = "HasErrors" then child.Value |> ignore)

    parent.UpdateModel { Own = Valid; Child = Invalid "wrong" }

    test <@ hasErrors parent @>
    // First the errors of the parent are gone, then the child brings its own
    Assert.Equal<bool> ([ false; true ], announced)


  /// <summary>
  /// <see cref="DynamicViewModel"/> does not inherit <see cref="ViewModelBase"/> and has an update of its own,
  /// so the test above does not cover it. The parent announces that its own errors are gone. A view shows the child
  /// because of that and reads its property for the first time, and this read brings the errors of the child.
  /// The parent must announce them too, although its update is not finished yet.
  /// </summary>
  [<Fact>]
  let ``DynamicViewModel: when a listener of the announcement of HasErrors makes a child change, it must trigger PC on HasErrors again`` () =
    let bindings =
      [ ParentWithOwnRuleVm.OwnBinding |> Binding.boxT
        ParentWithOwnRuleVm.ChildBinding |> Binding.boxT ]
    let parent = DynamicViewModel<OwnAndChildModel, string>(args { Own = Invalid "wrong"; Child = Valid }, bindings)
    let child : ChildVm = parent?Child
    let announced = hasErrorsAnnouncements parent
    (parent :> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
      if e.PropertyName = "HasErrors" then child.Value |> ignore)

    IViewModel.updateModel (parent, { Own = Valid; Child = Invalid "wrong" })

    test <@ hasErrors parent @>
    // First the errors of the parent are gone, then the child brings its own
    Assert.Equal<bool> ([ false; true ], announced)


  /// <summary>
  /// <see cref="INotifyDataErrorInfo"/> announces errors through <see cref="INotifyDataErrorInfo.ErrorsChanged"/>,
  /// so a child view model of the application's own need not raise anything for <see cref="INotifyDataErrorInfo.HasErrors"/>.
  /// </summary>
  [<Fact>]
  let ``when a child raises only ErrorsChanged, the parent must trigger PC on HasErrors once per change`` () =
    let parent = OwnChildParentVm(args Valid)
    let child = parent.Child
    let announced = hasErrorsAnnouncements parent

    child.SetErrors [ "wrong" ]

    test <@ hasErrors parent @>

    child.SetErrors []

    test <@ hasErrors parent = false @>
    Assert.Equal<bool> ([ true; false ], announced)


  /// Reading the errors of one child can make another child validate for the first time, after the parent asked that one.
  /// The parent must not keep the value that it got then, or it announces no change when the errors are gone.
  [<Fact>]
  let ``when a child makes its sibling validate while the parent reads HasErrors, the parent must trigger PC on HasErrors once per change`` () =
    let parent = SiblingsVm(args (Invalid "wrong"))
    parent.First |> ignore // no errors yet: the child validates only once its binding is registered
    let announced = hasErrorsAnnouncements parent

    parent.Second |> ignore // registers the second child, and reading its errors reads the first one

    test <@ hasErrors parent @>

    IViewModel.updateModel (parent.First, Valid)

    test <@ hasErrors parent = false @>
    Assert.Equal<bool> ([ true; false ], announced)


  /// <summary>
  /// A <see cref="DynamicViewModel"/> reads the errors of its children while it is constructed, and does not hear them then.
  /// It must not record the value that the first read got.
  /// </summary>
  [<Fact>]
  let ``DynamicViewModel: when a child makes its sibling validate while the parent is constructed, it must trigger PC on HasErrors when the errors are gone`` () =
    let first = ref ValueNone
    let createFirst (childArgs: ViewModelArgs<Validity, string>) =
      let child = ChildVm childArgs
      first.Value <- ValueSome child
      child
    let createSecond childArgs = ReadingChildVm(childArgs, fun () -> first.Value |> ValueOption.get)
    let bindings =
      [ Binding.SubModelT.req createFirst "First" |> Binding.addSubModelErrors |> Binding.boxT
        Binding.SubModelT.req createSecond "Second" |> Binding.addSubModelErrors |> Binding.boxT ]
    let parent = DynamicViewModel<Validity, string>(args (Invalid "wrong"), bindings)
    let announced = hasErrorsAnnouncements parent

    test <@ hasErrors parent @>

    IViewModel.updateModel (parent, Valid)

    test <@ hasErrors parent = false @>
    Assert.Equal<bool> ([ false ], announced)


  /// The predicate of counted errors is the code of the application, and it can read a property for the first time.
  /// The parent must keep the binding that this read registers.
  [<Fact>]
  let ``when the predicate of counted errors reads a property while the child is registered, the parent must keep its errors`` () =
    let parent = PredicateReadingVm(args (Invalid "wrong"))

    parent.Child |> ignore // evaluates the predicate, and that registers Own

    test <@ hasErrors parent @>
    Assert.Equal<string> ([ "wrong" ], (parent :> INotifyDataErrorInfo).GetErrors "Own" |> Seq.cast<string>)


  /// The predicate is evaluated on each update too, and a read in it can register a binding then.
  [<Fact>]
  let ``when the predicate of counted errors reads a property during an update, the parent must keep its errors`` () =
    let parent = PredicateReadingVm(args Valid)
    parent.Child |> ignore // the predicate does not read Own while the model is valid

    parent.UpdateModel (Invalid "wrong")

    test <@ hasErrors parent @>
    Assert.Equal<string> ([ "wrong" ], (parent :> INotifyDataErrorInfo).GetErrors "Own" |> Seq.cast<string>)


  /// The factory can hand out one view model again and again, for example one that the application keeps.
  /// The parent must listen to it once, or every reopening makes the parent handle each notification once more.
  [<Fact>]
  let ``when the factory returns the same child again, the parent must handle each notification of it once`` () =
    let child = KeptChildVm()
    let bindings = [ Binding.SubModelT.vopt (fun _ -> child) "Child" |> Binding.addSubModelErrors |> Binding.boxT ]
    let parent = DynamicViewModel<Validity voption, string>(args (ValueSome Valid), bindings)
    for _ in 1 .. 3 do
      IViewModel.updateModel (parent, ValueNone) // closes the child
      IViewModel.updateModel (parent, ValueSome Valid) // and the factory returns it again
    child.HasErrorsReads <- 0

    child.RaisePropertyChanged "HasErrors"
    child.RaiseErrorsChanged "Value"

    // One read for each of the two notifications: the parent compares its HasErrors once for each
    test <@ child.HasErrorsReads = 2 @>


  // Not inlined, so that nothing on the stack of the test keeps the parent alive
  [<MethodImpl(MethodImplOptions.NoInlining)>]
  let private createParentOf (child: KeptChildVm) (isStatic: bool) =
    if isStatic then
      let parent = KeptChildParentVm(args Valid, child)
      parent.Child |> ignore // registers the binding, which creates the child
      WeakReference parent
    else
      let bindings = [ Binding.SubModelT.req (fun _ -> child) "Child" |> Binding.addSubModelErrors |> Binding.boxT ]
      WeakReference (DynamicViewModel<Validity, string>(args Valid, bindings))


  /// <summary>
  /// A child that the application keeps gets one parent after another. One handler of each of its events serves
  /// all of them, because a handler for each parent would stay on the child after the parent is gone.
  /// </summary>
  [<Fact>]
  let ``when a child gets one parent after another, it must keep one handler of each event`` () =
    let child = KeptChildVm()

    for isStatic in [ true; false; true ] do
      createParentOf child isStatic |> ignore

    test <@ child.PropertyChangedHandlerCount = 1 @>
    test <@ child.ErrorsChangedHandlerCount = 1 @>


  /// The one handler serves every parent that is there, and none that is gone.
  [<Fact>]
  let ``when parents share a child, each of those that are alive must handle a notification of it`` () =
    let child = KeptChildVm()
    createParentOf child true |> ignore
    let first = KeptChildParentVm(args Valid, child)
    let second = KeptChildParentVm(args Valid, child)
    first.Child |> ignore
    second.Child |> ignore
    GC.Collect ()
    GC.WaitForPendingFinalizers ()
    GC.Collect ()
    child.HasErrorsReads <- 0

    child.RaisePropertyChanged "HasErrors"

    test <@ child.HasErrorsReads = 2 @>
    GC.KeepAlive first
    GC.KeepAlive second


  /// <summary>
  /// The errors pass from the parent to its child in one update, so <see cref="INotifyDataErrorInfo.HasErrors"/>
  /// stays <see langword="true"/>. The predicate reads a new property in the middle of that update,
  /// when the own errors are gone already and those of the child do not count yet.
  /// </summary>
  [<Fact>]
  let ``when an update moves the errors to a child and the predicate reads a new property, must not trigger PC on HasErrors`` () =
    let parent = HandoverVm(args { First = Invalid "wrong"; Second = Invalid "wrong" })
    parent.Own |> ignore
    parent.Child.Value |> ignore // the child registers its validation
    let announced = hasErrorsAnnouncements parent

    parent.UpdateModel { First = Valid; Second = Invalid "wrong" }

    test <@ hasErrors parent @>
    Assert.Equal<bool> ([], announced)


  /// <summary>
  /// A child can be updated by itself, and a handler of an earlier event of that update can change what its override
  /// returns, so only the value at the end of the update counts. The parent must not take the one in between.
  /// </summary>
  [<Fact>]
  let ``when a handler changes the overriding value of a child back during its update, the parent must not trigger PC on HasErrors`` () =
    let child = BoundOverridingVm Valid
    (child :> INotifyDataErrorInfo).HasErrors |> ignore // the child registers the binding that its override reads
    let parent = BuiltInChildParentVm(args Valid, child)
    parent.Child |> ignore
    let announced = hasErrorsAnnouncements parent
    (child :> INotifyDataErrorInfo).ErrorsChanged.Add (fun _ -> child.Enabled <- false)

    child.UpdateModel (Invalid "wrong")

    test <@ hasErrors parent = false @>
    Assert.Equal<bool> ([], announced)


  /// A child that the application keeps must not keep its parents alive with it.
  [<Theory>]
  [<InlineData(true)>] // a ViewModelBase parent
  [<InlineData(false)>] // a DynamicViewModel parent
  let ``when a child outlives its parent, the child must not keep the parent alive`` (isStatic: bool) =
    let child = KeptChildVm()

    let parent = createParentOf child isStatic
    GC.Collect ()
    GC.WaitForPendingFinalizers ()
    GC.Collect ()

    test <@ not parent.IsAlive @>
    GC.KeepAlive child // the child lived while the parent was collected


module EntityValidation =

  let private errorsOf (vm: INotifyDataErrorInfo) (name: string | null) =
    vm.GetErrors name |> Seq.cast<string> |> Seq.toList


  /// <summary>
  /// A caller asks <see cref="INotifyDataErrorInfo.GetErrors"/> for the errors of the whole object
  /// with <see langword="null"/> or with an empty name, and both must work.
  /// </summary>
  [<Fact>]
  let ``when registered in the constructor, GetErrors must return the entity-level errors for null and for an empty name`` () =
    let vm = PeriodVm { Start = 2; End = 1 }
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors @>
    test <@ errorsOf vm' null = [ "the start must not be later than the end" ] @>
    test <@ errorsOf vm' "" = [ "the start must not be later than the end" ] @>

    vm.UpdateModel { Start = 1; End = 2 }

    test <@ vm'.HasErrors = false @>
    test <@ errorsOf vm' null = [] @>
    test <@ errorsOf vm' "" = [] @>


  /// <summary>
  /// After <see cref="INotifyDataErrorInfo.ErrorsChanged"/> with an empty name a view reads the errors of the whole model again,
  /// so every change of them must raise it. <see cref="INotifyDataErrorInfo.HasErrors"/> only says whether there are errors,
  /// so one error in place of another must not raise <see cref="INotifyPropertyChanged.PropertyChanged"/> for it.
  /// </summary>
  [<Fact>]
  let ``when the errors change, must trigger EC for the empty name, and PC on HasErrors only when they appear or are gone`` () =
    let vm = RuleBaseVm Valid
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
    let vm = PeriodVm { Start = 1; End = 2 }
    vm.Start |> ignore // the first read registers the binding of the property
    let events = EventCounter vm

    // The start changes in each update
    vm.UpdateModel { Start = 3; End = 2 }
    vm.UpdateModel { Start = 1; End = 5 }
    vm.UpdateModel { Start = 7; End = 7 }

    test <@ events.NumPcTriggersFor "" = 0 @>
    test <@ events.NumPcTriggersFor "Start" = 3 @>


  /// <summary>
  /// A listener reads the first value of <see cref="INotifyDataErrorInfo.HasErrors"/> when it subscribes,
  /// so errors that the constructor finds are not a change.
  /// </summary>
  [<Fact>]
  let ``when the errors are there from the start, must trigger PC on HasErrors only when they are gone`` () =
    let vm = PeriodVm { Start = 2; End = 1 }
    let announced = hasErrorsAnnouncements vm

    vm.UpdateModel { Start = 3; End = 1 } // the same errors
    vm.UpdateModel { Start = 1; End = 2 } // no errors

    Assert.Equal<bool> ([ false ], announced)


  /// <summary>
  /// While the base class is being constructed, the fields of a subclass are not set yet,
  /// so a call of its override of <see cref="ViewModelBase.HasErrors"/> from there fails.
  /// </summary>
  [<Fact>]
  let ``when the constructor of a base class registers the validation, an override of HasErrors must not be read there`` () =
    let vm = DerivedRuleVm Valid // the override would throw if the base class read it
    let events = EventCounter vm
    let vm' = vm :> INotifyDataErrorInfo

    test <@ vm'.HasErrors = false @>

    vm.UpdateModel (Invalid "wrong")

    test <@ vm'.HasErrors @>
    test <@ events.NumPcTriggersFor "HasErrors" = 1 @>


  /// <summary>
  /// The constructor records the value of the base class, but a listener reads the override. When the override
  /// hides the errors as the listener subscribes, the update after it shows them has to announce them.
  /// </summary>
  [<Fact>]
  let ``when an override hides the errors from the first listener and shows them later, must trigger PC on HasErrors`` () =
    let vm = SwitchedRuleVm(Invalid "wrong")
    let announced = hasErrorsAnnouncements vm

    vm.IsOn <- true
    vm.UpdateModel (Invalid "wrong")

    Assert.Equal<bool> ([ true ], announced)


  /// A listener that is there before the validation is registered reads the override, so that is what it must hear about.
  [<Fact>]
  let ``when the validation is registered after a listener and the override shows its errors later, must trigger PC on HasErrors`` () =
    let vm = LateRuleVm(Invalid "wrong")
    let announced = hasErrorsAnnouncements vm

    vm.Register ()
    vm.IsOn <- true
    vm.UpdateModel (Invalid "wrong")

    Assert.Equal<bool> ([ true ], announced)


  /// The errors of the whole model have one name, the empty one. A view model therefore has one such validation,
  /// and all rules go into one function.
  [<Fact>]
  let ``when the validation is registered twice, must fail and name the reason`` () =
    let vm = PeriodVm { Start = 1; End = 2 }

    raisesWith<InvalidOperationException> <@ vm.AddAgain () @> (fun e -> <@ e.Message.Contains "already has entity-level validation" @>)
