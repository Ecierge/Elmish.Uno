namespace Elmish.Uno

open System
open System.Dynamic
open System.Collections.Generic
open System.Collections.ObjectModel
open Microsoft.Extensions.Logging
open Microsoft.UI.Xaml.Data
open FsToolkit.ErrorHandling

open BindingVmHelpers

type private INotifyPropertyChanged = System.ComponentModel.INotifyPropertyChanged
type private PropertyChangedEventHandler = System.ComponentModel.PropertyChangedEventHandler
type private PropertyChangedEventArgs = System.ComponentModel.PropertyChangedEventArgs

type private INotifyDataErrorInfo = System.ComponentModel.INotifyDataErrorInfo
type private DataErrorsChangedEventArgs = System.ComponentModel.DataErrorsChangedEventArgs

/// Represents all necessary data used to create a binding.
type Binding<'model, 'msg, 't when 'msg : not null> =
  internal
    { Name: string
      Data: BindingData<'model, 'msg, 't> }

type Binding<'model, 'msg when 'msg : not null> = Binding<'model, 'msg, objnull>


[<AutoOpen>]
module internal Helpers =

  let createBinding data name =
    { Name = name
      Data = data |> BindingData.boxT }

  let createBindingT data name =
    { Name = name
      Data = data }

  type SubModelSelectedItemLast with
    member this.CompareBindings() : Binding<'model, 'msg> -> Binding<'model, 'msg> -> int =
      fun a b -> this.Recursive(a.Data) - this.Recursive(b.Data)

type IViewModel<'model, 'msg> =
  abstract member CurrentModel: 'model
  abstract member UpdateModel: 'model -> unit

module internal IViewModel =
  let currentModel (vm: #IViewModel<'model, 'msg>) = vm.CurrentModel
  let updateModel (vm: #IViewModel<'model, 'msg>, m: 'model) = vm.UpdateModel(m)

type internal ViewModelHelper<'model, 'msg> =
  { GetSender: unit -> obj
    LoggingArgs: LoggingViewModelArgs
    Model: 'model
    Bindings: Map<string, VmBinding<'model, 'msg, objnull>>
    /// <summary>
    /// The errors of the validated bindings by binding name. <see cref="GetErrors"/> reads them.
    /// </summary>
    ValidationErrors: Map<string, string list ref>
    /// <summary>
    /// The same error cells as in <see cref="ValidationErrors"/>, in an array that <see cref="HasErrors"/> walks without allocating.
    /// It is rebuilt only when a binding is registered.
    /// </summary>
    ErrorCells: string list ref array
    /// One check per sub-model binding that is marked to count the errors of its child view models.
    /// A check reads the current children, so the array is rebuilt only when a binding is registered.
    ChildChecks: ChildErrorsCheck<'model> array
    /// <summary>
    /// The last value of <see cref="HasErrors"/> that <see cref="INotifyPropertyChanged.PropertyChanged"/> announced.
    /// All copies of the helper share it.
    /// </summary>
    HasErrorsAnnounced: bool ref
    /// <summary>
    /// How many times <see cref="INotifyPropertyChanged.PropertyChanged"/> announced <see cref="HasErrors"/>.
    /// All copies of the helper share it.
    /// </summary>
    HasErrorsAnnouncementsCount: int ref
    PropertyChanged: Event<PropertyChangedEventHandler, PropertyChangedEventArgs>
    ErrorsChanged: DelegateEvent<EventHandler<DataErrorsChangedEventArgs>> }

  member x.HasErrors =
    // WPF calls this too often, so don't log https://github.com/elmish/Elmish.Uno/issues/354
    // Plain loops: no Seq pipeline, no closure and no enumerator, so a call allocates nothing
    let cells = x.ErrorCells
    let mutable i = 0
    while i < cells.Length && cells[i].Value.IsEmpty do
      i <- i + 1
    if i < cells.Length then
      true
    else
      let checks = x.ChildChecks
      let mutable j = 0
      while j < checks.Length && not (checks[j].Counted && checks[j].AnyChildHasErrors ()) do
        j <- j + 1
      j < checks.Length

  member x.GetErrors name =
    let name = name |> ValueOption.ofObj |> ValueOption.defaultValue "" // entity-level errors are being requested when given null or "", and they are registered under the empty name  https://docs.microsoft.com/en-us/dotnet/api/system.componentmodel.inotifydataerrorinfo.geterrors#:~:text=null%20or%20Empty%2C%20to%20retrieve%20entity-level%20errors
    x.LoggingArgs.log.LogTrace("[{BindingNameChain}] GetErrors {BindingName}", x.LoggingArgs.nameChain, name)
    x.ValidationErrors
    |> IReadOnlyDictionary.tryFind name
    |> ValueOption.map (fun errors -> errors.Value |> Seq.cast<obj>)
    |> ValueOption.defaultValue Seq.empty
    |> (fun x -> x)

  interface INotifyPropertyChanged with
#nowarn 3261 // Nullness warning
    [<CLIEvent>]
    member x.PropertyChanged = x.PropertyChanged.Publish
#warnon 3261 // Nullness warning

  interface INotifyDataErrorInfo with
#nowarn 3261 // Nullness warning
    [<CLIEvent>]
    member x.ErrorsChanged = x.ErrorsChanged.Publish
#warnon 3261 // Nullness warning
    member x.HasErrors = x.HasErrors
    member x.GetErrors name = x.GetErrors name

module internal ViewModelHelper =

  /// <summary>
  /// Evaluates the predicate of a counted child. A view model does it when it gets the child and when its model changes,
  /// and not on every read of <see cref="ViewModelHelper.HasErrors"/>.
  /// The predicate is the code of the application, and it can read a property for the first time, which registers a binding.
  /// So the view model stores its helper before this call: a helper that was taken earlier would drop that registration.
  /// </summary>
  let evaluateCounts model (check: ChildErrorsCheck<'model>) =
    check.Counted <- check.Counts model

  let create getSender args bindings validationErrors childChecks =
    let helper = {
      GetSender = getSender
      LoggingArgs = args.loggingArgs
      Model = args.initialModel
      ValidationErrors = validationErrors
      ErrorCells = validationErrors |> Seq.map (fun (Kvp (_, errors)) -> errors) |> Seq.toArray
      ChildChecks = childChecks
      HasErrorsAnnounced = ref false
      HasErrorsAnnouncementsCount = ref 0
      Bindings = bindings
      PropertyChanged = Event<PropertyChangedEventHandler, PropertyChangedEventArgs>()
      ErrorsChanged = DelegateEvent<EventHandler<DataErrorsChangedEventArgs>>()
    }
    childChecks |> Array.iter (evaluateCounts args.initialModel)
    // A read can make a child create a validated binding that the read passed already, so it is read a second time
    helper.HasErrors |> ignore
    // The initial value is what a listener reads on subscribing, so it is not a change
    helper.HasErrorsAnnounced.Value <- helper.HasErrors
    helper

  let empty getSender args =
    create getSender args Map.empty Map.empty Array.empty

  /// Registers a binding that is created after the helper: a static view model creates a binding on the first read of its property.
  /// The predicate of the child check is not evaluated here, see <see cref="evaluateCounts"/>.
  let withBinding name binding (errors: string list ref voption) (childCheck: ChildErrorsCheck<'model> voption) helper =
    let helper = { helper with Bindings = helper.Bindings.Add (name, binding) }
    let helper =
      match errors with
      | ValueSome errors ->
        { helper with
            ValidationErrors = helper.ValidationErrors.Add (name, errors)
            ErrorCells = [| yield! helper.ErrorCells; yield errors |] }
      | ValueNone -> helper
    match childCheck with
    | ValueSome check -> { helper with ChildChecks = [| yield! helper.ChildChecks; yield check |] }
    | ValueNone -> helper

  let withModel newModel helper =
    { helper with Model = newModel }

  let getEventsToRaise newModel helper =
    helper.Bindings
      |> Seq.collect (fun (Kvp (name, binding)) -> Update(helper.LoggingArgs, name).Recursive(helper.Model, newModel, binding))
      |> Seq.toList

  let private raisePropertyChanged helper name =
    helper.LoggingArgs.log.LogTrace("[{BindingNameChain}] PropertyChanged {BindingName}", helper.LoggingArgs.nameChain, name)
    helper.PropertyChanged.Trigger(helper.GetSender (), PropertyChangedEventArgs name)

  let raiseEvents eventsToRaise helper =
    let {
      log = log
      nameChain = nameChain } = helper.LoggingArgs

    let raiseCanExecuteChanged (name: string, cmd: Command) =
      log.LogTrace("[{BindingNameChain}] command CanExecuteChanged {BindingName}", nameChain, name)
      cmd.RaiseCanExecuteChanged ()
    let raiseErrorsChanged name =
      log.LogTrace("[{BindingNameChain}] ErrorsChanged {BindingName}", nameChain, name)
      helper.ErrorsChanged.Trigger([| helper.GetSender (); box <| DataErrorsChangedEventArgs name |])

    eventsToRaise
    |> Seq.iter (function
      | ErrorsChanged name -> raiseErrorsChanged name
      | PropertyChanged name -> raisePropertyChanged helper name
      | CanExecuteChanged (name, cmd) -> raiseCanExecuteChanged (name, cmd))

  /// <summary>
  /// The value of <see cref="ViewModelHelper.HasErrors"/>, or of its override, for a comparison with the last announced one.
  /// A read can make a child create a validated binding after the read passed that child, so a value that differs
  /// from the announced one is read again, and the second read has that binding. An equal value is read once.
  /// </summary>
  let inline currentHasErrors ([<InlineIfLambda>] readHasErrors: unit -> bool) helper =
    let hasErrors = readHasErrors ()
    if hasErrors = helper.HasErrorsAnnounced.Value then hasErrors else readHasErrors ()

  /// <summary>
  /// Records that <see cref="INotifyPropertyChanged.PropertyChanged"/> is about to announce the given value of <see cref="ViewModelHelper.HasErrors"/>.
  /// </summary>
  let recordHasErrorsAnnouncement hasErrors helper =
    helper.HasErrorsAnnounced.Value <- hasErrors
    helper.HasErrorsAnnouncementsCount.Value <- helper.HasErrorsAnnouncementsCount.Value + 1

  /// <summary>
  /// Raises <see cref="INotifyPropertyChanged.PropertyChanged"/> for <see cref="ViewModelHelper.HasErrors"/>, which tells
  /// a listener to read the given value, whether it differs from the last announced one or not.
  /// </summary>
  let announceHasErrors hasErrors helper =
    recordHasErrorsAnnouncement hasErrors helper
    raisePropertyChanged helper (nameof helper.HasErrors)

  /// <summary>
  /// Raises <see cref="INotifyPropertyChanged.PropertyChanged"/> for <see cref="ViewModelHelper.HasErrors"/> when the given value differs from the last announced one.
  /// The view model classes call it when a binding is registered, when a child tells them that it changed
  /// and, for a <see cref="DynamicViewModel"/>, after an update of the model.
  /// The value is passed in because a <see cref="ViewModelBase"/> subclass can override <see cref="ViewModelBase.HasErrors"/>.
  /// </summary>
  let raiseHasErrorsIfChanged hasErrors helper =
    if helper.HasErrorsAnnounced.Value <> hasErrors then
      announceHasErrors hasErrors helper

  /// <summary>
  /// As <see cref="raiseHasErrorsIfChanged"/>, after an update of the model. When the update announced nothing yet, it also raises
  /// when the value differs from the one before the update: the base class cannot read an override of <see cref="ViewModelBase.HasErrors"/>
  /// in its constructor, so an override can be <see langword="true"/> although nothing announced it.
  /// </summary>
  let raiseHasErrorsAfterUpdate hadErrors announcementsCountBefore hasErrors helper =
    if hasErrors <> helper.HasErrorsAnnounced.Value
       || (helper.HasErrorsAnnouncementsCount.Value = announcementsCountBefore && hasErrors <> hadErrors) then
      announceHasErrors hasErrors helper

  let getFunctionsForSubModelSelectedItem loggingArgs initializedBindings (name: string) =
    let log = loggingArgs.log
    initializedBindings
    |> IReadOnlyDictionary.tryFind name
    |> function
      | ValueSome b ->
        match FuncsFromSubModelSeqKeyed().Recursive(b |> MapOutputType.unboxVm) with
        | Some x -> ValueSome x
        | None -> log.LogError("SubModelSelectedItem binding referenced binding {SubModelSeqBindingName} but it is not a SubModelSeq binding", name)
                  ValueNone
      | ValueNone -> log.LogError("SubModelSelectedItem binding referenced binding {SubModelSeqBindingName} but no binding was found with that name", name)
                     ValueNone

type DynamicViewModel<'model, 'msg when 'model : not null and 'msg : not null>
      ( args: ViewModelArgs<'model, 'msg>,
        bindings: Binding<'model, 'msg> list)
      as this =
  inherit DynamicObject()

  let { initialModel = initialModel
        dispatch = dispatch
        loggingArgs = loggingArgs
      } = args

  let { log = log
        nameChain = nameChain
      } = loggingArgs

  // Children tell the parent about HasErrors changes through this. It stays suspended until the bindings exist.
  let childErrors = ChildErrorsListener(suspended = true)

  let (bindings, validationErrors, childChecks) =
    let initializeBinding initializedBindings binding =
      Initialize(loggingArgs, binding.Name, ViewModelHelper.getFunctionsForSubModelSelectedItem loggingArgs initializedBindings, childErrors)
        .Recursive(initialModel, dispatch, (fun () -> this |> IViewModel.currentModel :> obj), (fun () -> this |> IViewModel.currentModel), binding.Data)

    log.LogTrace("[{BindingNameChain}] Initializing bindings", nameChain)

    let bindingDict = Dictionary<string, VmBinding<'model, 'msg, objnull>>(bindings.Length)
    let validationDict = Dictionary<string, string list ref>()
    let childCheckList = ResizeArray<ChildErrorsCheck<'model>>()

    let sortedBindings =
      bindings
      |> List.sortWith (SubModelSelectedItemLast().CompareBindings())
    for b in sortedBindings do
      if bindingDict.ContainsKey b.Name then
        log.LogError("Binding name {BindingName} is duplicated. Only the first occurrence will be used.", b.Name)
      else
        option {
          let! vmBinding = initializeBinding bindingDict b
          do bindingDict.Add(b.Name, vmBinding)
          do SubModelErrorsCheck(loggingArgs, b.Name).Recursive(vmBinding) |> ValueOption.iter childCheckList.Add
          let! errorList = FirstValidationErrors().Recursive(vmBinding)
          do validationDict.Add(b.Name, errorList)
          return ()
        } |> Option.defaultValue ()
    (bindingDict    |> Seq.map (|KeyValue|) |> Map.ofSeq,
     validationDict |> Seq.map (|KeyValue|) |> Map.ofSeq,
     childCheckList.ToArray())

  let mutable helper =
    ViewModelHelper.create
      (fun () -> this)
      args
      bindings
      validationErrors
      childChecks

  let currentHasErrors () =
    ViewModelHelper.currentHasErrors (fun () -> helper.HasErrors) helper

  let raiseHasErrorsIfChanged () =
    ViewModelHelper.raiseHasErrorsIfChanged (currentHasErrors ()) helper

  do
    childErrors.OnChanged <- raiseHasErrorsIfChanged
    childErrors.Suspended <- false

  member internal _.Bindings = bindings

  member internal _.CurrentModel : 'model = helper.Model

  interface IAnnouncesHasErrors

  interface IViewModel<'model, 'msg> with
    member _.CurrentModel : 'model = helper.Model

    member _.UpdateModel (newModel: 'model) : unit =
      // The children are updated here, and the end announces the change of HasErrors that their updates cause
      childErrors.Suspended <- true
      try
        let eventsToRaise = ViewModelHelper.getEventsToRaise newModel helper
        // A binding can be named HasErrors, and a parent reads its notification as one about the errors. So it is
        // raised when the other events are and the errors are final, and it then announces the errors as well
        let hasErrorsBinding = PropertyChanged (nameof helper.HasErrors)
        let isHasErrorsBindingChanged = eventsToRaise |> List.contains hasErrorsBinding
        helper <- helper |> ViewModelHelper.withModel newModel
        helper.ChildChecks |> Array.iter (ViewModelHelper.evaluateCounts newModel)
        ViewModelHelper.raiseEvents (eventsToRaise |> List.filter ((<>) hasErrorsBinding)) helper
        // Not suspended any more: a listener of the announcement can make a child change, and the parent must hear that
        childErrors.Suspended <- false
        if isHasErrorsBindingChanged then
          ViewModelHelper.announceHasErrors (currentHasErrors ()) helper
        else
          raiseHasErrorsIfChanged ()
      finally
        childErrors.Suspended <- false

  member internal _.TryGetMemberCore (name: string, binding: VmBinding<'model, 'msg, objnull>, result: byref<objnull>) =
    try
      match Get(nameChain).Recursive(helper.Model, binding) with
      | Ok v ->
        result <- v
        true
      | Error e ->
        match e with
        | GetError.OneWayToSource -> log.LogError("[{BindingNameChain}] TryGetMember FAILED: Binding {BindingName} is read-only", nameChain, name)
        | GetError.SubModelSelectedItem d -> log.LogError("[{BindingNameChain}] TryGetMember FAILED: Failed to find an element of the SubModelSeq binding {SubModelSeqBindingName} with ID {ID} in the getter for the binding {BindingName}", d.NameChain, d.SubModelSeqBindingName, d.Id, name)
        | GetError.ToNullError (ValueOption.ToNullError.ValueCannotBeNull nonNullTypeName) -> log.LogError("[{BindingNameChain}] TryGetMember FAILED: Binding {BindingName} is null, but type {Type} is non-nullable", nameChain, name, nonNullTypeName)
        result <- null
        false
    with e ->
      log.LogError(e, "[{BindingNameChain}] TryGetMember FAILED: Exception thrown while processing binding {BindingName}", nameChain, name)
      reraise ()

  member internal vm.TryGetMemberCore (name: string, binding: VmBinding<'model, 'msg, objnull>) =
    let mutable result = null
    let _ = vm.TryGetMemberCore(name, binding, &result)
    result

  override vm.TryGetMember (binder, result) =
    let name = binder.Name
    log.LogTrace("[{BindingNameChain}] TryGetMember {BindingName}", nameChain, name)
    match bindings.TryGetValue name with
    | false, _ ->
        log.LogError("[{BindingNameChain}] TryGetMember FAILED: Property {BindingName} doesn't exist", nameChain, name)
        false
    | true, binding ->
      vm.TryGetMemberCore(name, binding, &result)

  member internal _.TrySetMemberCore (name, binding: VmBinding<'model, 'msg, objnull>, value) =
    try
      let success = Set(value).Recursive(helper.Model, binding)
      if not success then
        log.LogError("[{BindingNameChain}] TrySetMember FAILED: Binding {BindingName} is read-only", nameChain, name)
      success
    with e ->
      log.LogError(e, "[{BindingNameChain}] TrySetMember FAILED: Exception thrown while processing binding {BindingName}", nameChain, name)
      reraise ()

  override vm.TrySetMember (binder, value) =
    let name = binder.Name
    log.LogTrace("[{BindingNameChain}] TrySetMember {BindingName}", nameChain, name)
    match bindings.TryGetValue name with
    | false, _ ->
        log.LogError("[{BindingNameChain}] TrySetMember FAILED: Property {BindingName} doesn't exist", nameChain, name)
        false
    | true, binding ->
      vm.TrySetMemberCore(name, binding, value)


  override _.GetDynamicMemberNames () =
    log.LogTrace("[{BindingNameChain}] GetDynamicMemberNames", nameChain)
    bindings.Keys


  interface INotifyPropertyChanged with
#nowarn 3261 // Nullness warning
    [<CLIEvent>]
    member _.PropertyChanged = (helper :> INotifyPropertyChanged).PropertyChanged
#warnon 3261 // Nullness warning

  interface INotifyDataErrorInfo with
#nowarn 3261 // Nullness warning
    [<CLIEvent>]
    member _.ErrorsChanged = (helper :> INotifyDataErrorInfo).ErrorsChanged
#warnon 3261 // Nullness warning
    member _.HasErrors = (helper :> INotifyDataErrorInfo).HasErrors
    member _.GetErrors name = (helper :> INotifyDataErrorInfo).GetErrors name

  member private this.GetProperty(name : string) : ICustomProperty | null =
    if name = "CurrentModel" then DynamicCustomProperty<DynamicViewModel<'model,'msg>, obj>(name, fun vm -> vm.CurrentModel :> obj) :> _
    else
    match this.Bindings.TryGetValue name with
    | false, _ ->
      System.Diagnostics.Debugger.Break()
      null
    | true, binding ->
      GetCustomProperty(name).Recursive(binding, binding)

  interface ICustomPropertyProvider with

    member this.GetCustomProperty(name) = this.GetProperty(name)

    member this.GetIndexedProperty(name, _ : Type) = this.GetProperty(name)

    member this.GetStringRepresentation() = this.CurrentModel.ToString()

    member this.Type = this.CurrentModel.GetType()

and GetCustomProperty(name: string) =

  member internal _.Base (rootBinding: VmBinding<'model, 'msg, objnull>, vmBinding: BaseVmBinding<'bindingModel, 'bindingMsg, objnull>) : ICustomProperty | null =
    match vmBinding with
    | OneWay _ -> DynamicCustomProperty<DynamicViewModel<'model,'msg>, obj | null>(name, fun vm -> vm.TryGetMemberCore(name, rootBinding)) :> _
    | TwoWay _ ->
      DynamicCustomProperty<DynamicViewModel<'model,'msg>, obj | null>(name,
        (fun vm -> vm.TryGetMemberCore(name, rootBinding)),
        (fun vm value -> vm.TrySetMemberCore(name, rootBinding, value) |> ignore)) :> _
    | OneWaySeq data ->
      match data.Values.GetCollection() with
      | :? System.Collections.IList ->
        DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IList>(name,
          fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
      | :? System.Collections.IEnumerable ->
        DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IEnumerable>(name,
          fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
      | c -> raise (NotSupportedException $"Type '{c.GetType().FullName}' is not a collection")
    | OneWaySeqGrouped data ->
      match data.Values.GetCollection() with
      | :? System.Collections.IList ->
        DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IList>(name,
          fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
      | :? System.Collections.IEnumerable ->
        DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IEnumerable>(name,
          fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
      | c -> raise (NotSupportedException $"Type '{c.GetType().FullName}' is not a collection")
    | TwoWaySeq data ->
      match data.Values.GetCollection() with
      | :? System.Collections.IList ->
        DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IList>(name,
          fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
      | :? System.Collections.IEnumerable ->
        DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IEnumerable>(name,
          fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
      | c -> raise (NotSupportedException $"Type '{c.GetType().FullName}' is not a collection")
    | Cmd _ ->
      DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Windows.Input.ICommand>(name,
        fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
    | SubModel _
    | SubModelDialog _ ->
      DynamicCustomProperty<DynamicViewModel<'model,'msg>, obj | null>(name,
        fun vm -> vm.TryGetMemberCore(name, rootBinding)) :> _
    | SubModelWin _ ->
      DynamicCustomProperty<DynamicViewModel<'model,'msg>, obj | null>(name,
        fun vm -> vm.TryGetMemberCore(name, rootBinding)) :> _
    | SubModelSeqUnkeyed _
    | SubModelSeqKeyed _ ->
      DynamicCustomProperty<DynamicViewModel<'model,'msg>, System.Collections.IList>(name,
        fun vm -> vm.TryGetMemberCore(name, rootBinding) :?> _ | null) :> _
    | SubModelSelectedItem _ ->
      DynamicCustomProperty<DynamicViewModel<'model,'msg>, obj | null>(name,
        fun vm -> vm.TryGetMemberCore(name, rootBinding)) :> _

  member internal this.Recursive<'model, 'msg, 'bindingModel, 'bindingMsg when 'model : not null and 'msg : not null>
      (rootBinding: VmBinding<'model, 'msg, objnull>,
       binding: VmBinding<'bindingModel, 'bindingMsg, objnull>)
      : ICustomProperty | null =
    match binding with
    | BaseVmBinding b -> this.Base(rootBinding, b)
    | Cached b -> this.Recursive(rootBinding, b.Binding)
    | Validatation b -> this.Recursive(rootBinding, b.Binding)
    | SubModelErrors b -> this.Recursive(rootBinding, b.Binding)
    | Lazy b -> this.Recursive<'model, 'msg, objnull, objnull>(rootBinding, b.Binding)
    | AlterMsgStream b -> this.Recursive<'model, 'msg, objnull, objnull>(rootBinding, b.Binding)


open System.Runtime.CompilerServices
open System.Runtime.InteropServices

type ViewModelBase<'model, 'msg when 'model : not null and 'msg : not null>(args: ViewModelArgs<'model, 'msg>)
  as this =

  let mutable setBindings = Map.empty<String, VmBinding<'model, 'msg, objnull>>

  // The entity-level validation records the HasErrors of the base class, because the constructor cannot read
  // an override. A listener reads the override, so that is read when the next listener subscribes
  let mutable isBaseHasErrorsRecorded = false

  // Somebody subscribed to PropertyChanged, so the view model is constructed and its override can be read
  let mutable isListenedTo = false

  let mutable helper = ViewModelHelper.empty (fun () -> this) args

  let { loggingArgs = loggingArgs
        dispatch = dispatch } = args
  let { log = log; nameChain = nameChain } = loggingArgs

  // Children tell the parent about HasErrors changes through this. The property, not the helper, because a subclass can override HasErrors
  let childErrors = ChildErrorsListener(suspended = false)

  do childErrors.OnChanged <- fun () -> ViewModelHelper.raiseHasErrorsIfChanged (this.CurrentHasErrors ()) helper

  let initializeBinding initializedBindings binding =
    Initialize(loggingArgs, binding.Name, ViewModelHelper.getFunctionsForSubModelSelectedItem loggingArgs initializedBindings, childErrors)
      .Recursive((this |> IViewModel.currentModel), dispatch, (fun () -> this |> IViewModel.currentModel :> obj), (fun () -> this |> IViewModel.currentModel), binding.Data)

  member vm.NotifyPropertyChanged (name: string) =
    let trigger () =
      helper.PropertyChanged.Trigger(helper.GetSender (), PropertyChangedEventArgs name)
    // A listener reads HasErrors on its own name and on the empty one, which stands for all properties.
    // The change detection has to know the value that it reads then
    let isHasErrors = name = nameof vm.HasErrors
    if isHasErrors || String.IsNullOrEmpty name then
      let announcementsCountBefore = helper.HasErrorsAnnouncementsCount.Value
      // An override can register a binding on this read, and the registration announces the value
      let hasErrors = vm.CurrentHasErrors ()
      // A moved counter means that the read raised PropertyChanged for HasErrors already, so a notification of
      // that name would repeat it. The empty name is raised anyway: it stands for all properties, and the read
      // raised only HasErrors
      if not isHasErrors || helper.HasErrorsAnnouncementsCount.Value = announcementsCountBefore then
        ViewModelHelper.recordHasErrorsAnnouncement hasErrors helper
        trigger ()
    else
      trigger ()

  member vm.Get<'T> ([<Optional; DefaultParameterValue(null: string | null); CallerMemberName>] memberName: string | null) =
    fun (binding: string -> Binding<'model, 'msg, 'T>) ->
      let result =
        voption {
          let! name = memberName |> ValueOption.ofObj
          let! vmBinding = voption {
            match helper.Bindings.TryGetValue name with
            | true, value ->
              return value |> MapOutputType.unboxVm
            | false, _ ->
              let binding = binding name
              let! vmBinding = binding |> initializeBinding helper.Bindings
              // The factory, or a function that the initialization calls, can read the property that is being
              // registered, and that read registers the binding. A second registration would leave the error cell
              // of the first one behind, so the registered binding is used
              match helper.Bindings.TryGetValue name with
              | true, registered ->
                return registered |> MapOutputType.unboxVm
              | false, _ ->
                let errors = FirstValidationErrors().Recursive(vmBinding)
                let childCheck = SubModelErrorsCheck(loggingArgs, name).Recursive(vmBinding)
                helper <- helper |> ViewModelHelper.withBinding name (vmBinding |> MapOutputType.boxVm) errors childCheck
                childCheck |> ValueOption.iter (ViewModelHelper.evaluateCounts helper.Model)
                // A binding that has no errors has nothing to announce; one that has errors is new to the listeners
                match errors with
                | ValueSome errors when not errors.Value.IsEmpty -> ViewModelHelper.raiseEvents [ErrorsChanged name] helper
                | _ -> ()
                // A registration can happen inside an update, for example by the predicate of counted errors. Some
                // errors are new then and others old, so the update announces HasErrors when it is done
                if not childErrors.Suspended then
                  // The empty name is the entity-level validation, which a constructor registers. An override of HasErrors
                  // can read there what its subclass has not set yet, so the value of the base class is announced
                  // then. A registration after a subscription is not in the constructor, and the listener reads the override
                  let hasErrors =
                    if name = "" && not isListenedTo then
                      isBaseHasErrorsRecorded <- true
                      ViewModelHelper.currentHasErrors (fun () -> helper.HasErrors) helper
                    else vm.CurrentHasErrors ()
                  ViewModelHelper.raiseHasErrorsIfChanged hasErrors helper
                return vmBinding
          }
          return Get(nameChain).Recursive(helper.Model, vmBinding)
        }
      match result with
      | ValueNone ->
        log.LogError("[{BindingNameChain}] Get FAILED: Binding {BindingName} could not be constructed", nameChain, memberName)
        failwithf $"[%s{nameChain}] Get FAILED: Binding {memberName} could not be constructed"
      | ValueSome (Error e) ->
        match e with
        | GetError.OneWayToSource -> log.LogError("[{BindingNameChain}] Get FAILED: Binding {BindingName} is read-only", nameChain, memberName)
        | GetError.SubModelSelectedItem d -> log.LogError("[{BindingNameChain}] Get FAILED: Failed to find an element of the SubModelSeq binding {SubModelSeqBindingName} with ID {ID} in the getter for the binding {BindingName}", d.NameChain, d.SubModelSeqBindingName, d.Id, memberName)
        | GetError.ToNullError (ValueOption.ToNullError.ValueCannotBeNull nonNullTypeName) -> log.LogError("[{BindingNameChain}] Get FAILED: Binding {BindingName} is null, but type {Type} is non-nullable", nameChain, memberName, nonNullTypeName)
        failwithf $"[%s{nameChain}] Get FAILED: Binding {memberName} returned an error {e}"
      | ValueSome (Ok r) -> r

  member vm.Get<'T> (binding: Binding<'model, 'msg, 'T>) =
    vm.Get<'T>(binding.Name) (fun _ -> binding)

  member _.Set<'T> (value: 'T, [<Optional; DefaultParameterValue(null: string | null); CallerMemberName>] memberName: string | null) =
    fun (binding: string -> Binding<'model, 'msg, 'T>) ->
      try
        let success =
          voption {
            let! name = memberName |> ValueOption.ofObj
            let! vmBinding = voption {
              match setBindings.TryGetValue name with
              | true, value ->
                return value |> MapOutputType.unboxVm
              | false, _ ->
                let binding = binding name
                let! vmBinding = initializeBinding helper.Bindings binding
                setBindings <- setBindings.Add (name, vmBinding |> MapOutputType.boxVm)
                return vmBinding
            }
            return Set(value).Recursive(helper.Model, vmBinding)
          }
        if success = ValueSome false then
          log.LogError("[{BindingNameChain}] Set FAILED: Binding {BindingName} is read-only", nameChain, memberName)
        else if success = ValueNone then
          log.LogError("[{BindingNameChain}] Set FAILED: Binding {BindingName} could not be constructed", nameChain, memberName)
      with e ->
        log.LogError(e, "[{BindingNameChain}] Set FAILED: Exception thrown while processing binding {BindingName}", nameChain, memberName)
        reraise ()

  member vm.Set<'T> (binding: Binding<'model, 'msg, 'T>, value: 'T) =
    vm.Set<'T>(value, binding.Name) (fun _ -> binding)

  /// <summary>
  ///   Validates the model as a whole and not a single property, for example a rule across several properties.
  ///   Call it from the constructor, at most once, and put all rules into one function.
  ///   The errors are returned by <see cref="GetErrors"/> for <see langword="null"/> and for an empty property name,
  ///   <see cref="INotifyDataErrorInfo.ErrorsChanged"/> is raised for the empty property name when they change,
  ///   and they count in <see cref="HasErrors"/>.
  ///   While nothing listens to <see cref="INotifyPropertyChanged.PropertyChanged"/>, it does not call an override
  ///   of <see cref="HasErrors"/>, so a subclass of the class that calls it can override the property.
  ///   A subscription to the event makes the override be read, so the constructor of that class must not subscribe
  ///   to the event of its own view model.
  /// </summary>
  /// <param name="validate">Returns the errors associated with the given model.</param>
  /// <exception cref="InvalidOperationException">The view model already has entity-level validation.</exception>
  member vm.AddEntityValidation (validate: 'model -> string list) : unit =
    if helper.Bindings.ContainsKey "" then
      log.LogError("[{BindingNameChain}] AddEntityValidation FAILED: The view model already has entity-level validation, put all rules into one function", nameChain)
      invalidOp $"[%s{nameChain}] AddEntityValidation FAILED: The view model already has entity-level validation"
    vm.Get<objnull>(createBinding (BindingData.entityValidation validate) "") |> ignore

  abstract HasErrors : bool
  default _.HasErrors = helper.HasErrors
  member _.GetErrors name = helper.GetErrors name

  /// <summary>
  /// <see cref="HasErrors"/> for a comparison with the last announced value, read as <see cref="ViewModelHelper.currentHasErrors"/> says
  /// </summary>
  member private vm.CurrentHasErrors () =
    ViewModelHelper.currentHasErrors (fun () -> vm.HasErrors) helper

  /// Records what a new listener is about to read, when the recorded value is that of the base class
  member private vm.RecordHasErrorsForNewListener () =
    isListenedTo <- true
    if isBaseHasErrorsRecorded then
      isBaseHasErrorsRecorded <- false
      // The listeners that are there already hear of a difference; the new one reads the value itself
      ViewModelHelper.raiseHasErrorsIfChanged (vm.CurrentHasErrors ()) helper

  interface IAnnouncesHasErrors

  interface IViewModel<'model, 'msg> with
    member _.CurrentModel = helper.Model

    member vm.UpdateModel(newModel: 'model) =
      // A subclass can override HasErrors, so read the property and not the helper
      let hadErrors = vm.CurrentHasErrors ()
      let announcementsCountBefore = helper.HasErrorsAnnouncementsCount.Value
      // The children are updated here, and the end announces the change of HasErrors that their updates cause
      childErrors.Suspended <- true
      try
        // An override can read a binding named HasErrors. The end of the update announces HasErrors,
        // so the notification of that binding is left out
        let eventsToRaise =
          ViewModelHelper.getEventsToRaise newModel helper
          |> Seq.filter ((<>) (PropertyChanged (nameof vm.HasErrors)))
        helper <- helper |> ViewModelHelper.withModel newModel
        helper.ChildChecks |> Array.iter (ViewModelHelper.evaluateCounts newModel)
        ViewModelHelper.raiseEvents eventsToRaise helper
        // Not suspended any more: a listener of the announcement can make a child change, and the parent must hear that
        childErrors.Suspended <- false
        ViewModelHelper.raiseHasErrorsAfterUpdate hadErrors announcementsCountBefore (vm.CurrentHasErrors ()) helper
      finally
        childErrors.Suspended <- false

  interface INotifyPropertyChanged with
#nowarn 3261 // Nullness warning
    [<CLIEvent>]
    member vm.PropertyChanged =
      let event = (helper :> INotifyPropertyChanged).PropertyChanged
      { new IDelegateEvent<PropertyChangedEventHandler> with
          member _.AddHandler handler =
            vm.RecordHasErrorsForNewListener ()
            event.AddHandler handler
          member _.RemoveHandler handler = event.RemoveHandler handler }
#warnon 3261 // Nullness warning

  interface INotifyDataErrorInfo with
#nowarn 3261 // Nullness warning
    [<CLIEvent>]
    member _.ErrorsChanged = (helper :> INotifyDataErrorInfo).ErrorsChanged
#warnon 3261 // Nullness warning
    // The property and not the helper: a subclass can override HasErrors
    member vm.HasErrors = vm.HasErrors
    member _.GetErrors name = helper.GetErrors name
