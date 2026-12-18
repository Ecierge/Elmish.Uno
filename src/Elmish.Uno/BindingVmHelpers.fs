module internal Elmish.Uno.BindingVmHelpers

open System
open System.Collections
open System.Collections.Generic
open System.Collections.Specialized
open System.ComponentModel
open System.Runtime.CompilerServices
open Microsoft.Extensions.Logging
open Microsoft.UI.Xaml
open Microsoft.UI.Xaml.Controls
open FsToolkit.ErrorHandling

open Elmish

#nowarn "1204" // The function is for use by compiled F# code and should not be used directly

type UpdateData =
  | ErrorsChanged of Name : string
  | PropertyChanged of Name : string
  | CanExecuteChanged of Name : string * Command : Command

module UpdateData =
  let isPropertyChanged = function PropertyChanged _ -> true | _ -> false
  let isErrorsChanged = function ErrorsChanged _ -> true | _ -> false


type GetErrorSubModelSelectedItem =
  { NameChain: string
    SubModelSeqBindingName: string
    Id: string }

[<RequireQualifiedAccess>]
type GetError =
  | OneWayToSource
  | SubModelSelectedItem of GetErrorSubModelSelectedItem
  | ToNullError of ValueOption.ToNullError


module Helpers2 =
  let showNewWindow
      (winRef: WeakReference<Window>)
      (getWindow: 'model -> Dispatch<'msg> -> Window)
      (onCloseRequested: 'model -> 'msg voption)
      (preventClose: bool ref)
      dataContext
      (getCurrentModel: unit -> 'model)
      (dispatch: 'msg -> unit) =
    let win = getWindow (getCurrentModel ()) dispatch
    winRef.SetTarget win
    (*
     * A different thread might own this Window, so must use its DispatcherQueue.
     * Invoking asynchronously since ShowDialog is a blocking call. Otherwise,
     * invoking ShowDialog synchronously blocks the Elmish dispatch loop.
     *)
    win.DispatcherQueue.TryEnqueue(fun () ->
      match win.Content with
      | :? Microsoft.UI.Xaml.FrameworkElement as frameworkElement -> frameworkElement.DataContext <- dataContext
      | _ -> raise (NotSupportedException "Window content must be a FrameworkElement")
      win.Closed.Add(fun ev ->
        ev.Handled <- preventClose.Value
        getCurrentModel () |> onCloseRequested |> ValueOption.iter dispatch
      )
      win.Activate()
    ) |> ignore

  let showNewDialog
      (dlgRef: WeakReference<ContentDialog>)
      (getDialog: 'model -> Dispatch<'msg> -> ContentDialog)
      (onCloseRequested: 'model -> 'msg voption)
      (preventClose: bool ref)
      dataContext
      (getCurrentModel: unit -> 'model)
      (dispatch: 'msg -> unit) =
    let dlg = getDialog (getCurrentModel ()) dispatch
    dlgRef.SetTarget dlg
    (*
     * A different thread might own this Dialog, so must use its DispatcherQueue.
     * Invoking asynchronously since ShowDialog is a blocking call. Otherwise,
     * invoking ShowDialog synchronously blocks the Elmish dispatch loop.
     *)
    dlg.DispatcherQueue.TryEnqueue(fun () ->
      dlg.DataContext <- dataContext
      dlg.add_Closing(fun d args ->
        match dlg.CloseButtonCommand, dlg.PrimaryButtonCommand, dlg.SecondaryButtonCommand with
        | null, null, null -> ()
        | _ -> args.Cancel <- preventClose.Value
        getCurrentModel () |> onCloseRequested |> ValueOption.iter dispatch
      )
      dlg.ShowAsync() |> ignore
    ) |> ignore

  let measure (logPerformance: ILogger) (logLevel: LogLevel) (performanceLogThresholdMs: int) (name: string) (nameChain: string) (callName: string) f =
    if not <| logPerformance.IsEnabled(logLevel) then f
    else
      fun a ->
        let sw = System.Diagnostics.Stopwatch.StartNew ()
        let b = f a
        sw.Stop ()
        if sw.ElapsedMilliseconds >= int64 performanceLogThresholdMs then
          logPerformance.Log(logLevel, "[{BindingNameChain}] {CallName} ({Elapsed}ms): {MeasureName}", nameChain, callName, sw.ElapsedMilliseconds, name)
        b

  let measure2 (logPerformance: ILogger) (logLevel: LogLevel) performanceLogThresholdMs name nameChain callName f =
    if not <| logPerformance.IsEnabled(logLevel)
    then f
    else fun a -> measure logPerformance logLevel performanceLogThresholdMs name nameChain callName (f a)


type OneWayBinding<'model, 'T> = {
  OneWayData: OneWayData<'model, 'T>
}

type OneWayToSourceBinding<'model, 'T> = {
  Set: 'T -> 'model -> unit
}

type OneWaySeqBinding<'model, 'msg, 'T, 'aCollection, 'id when 'id : equality and 'id : not null> = {
  OneWaySeqData: OneWaySeqData<'model, 'msg, 'T, 'aCollection, 'id>
  Values: CollectionTarget<'T, 'aCollection>
}

type OneWaySeqGroupedBinding<'model, 'msg, 'T, 'aCollection, 'id, 'key when 'id : equality and 'id : not null and 'key : equality and 'key : not null> = {
  OneWaySeqGroupedData: OneWaySeqGroupedData<'model, 'msg, 'T, 'aCollection, 'id, 'key>
  Values: GroupedCollectionTarget<'T, 'aCollection, 'key>
}

type TwoWayBinding<'model, 'T> = {
  Get: 'model -> 'T
  Set: 'T -> 'model -> unit
}

type TwoWaySeqBinding<'model, 'msg, 'T, 'aCollection, 'id when 'id : equality and 'id : not null> = {
  TwoWaySeqData: TwoWaySeqData<'model, 'msg, 'T, 'aCollection, 'id>
  Values: CollectionTarget<'T, 'aCollection>
  Update: NotifyCollectionChangedEventArgs -> 'model -> unit
  mutable SuspendUpdates: bool
} with
  member this.ExecuteUpdate args model =
    if not this.SuspendUpdates then
      this.Update args model

type SubModelBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm> = {
  SubModelData: SubModelData<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm>
  Dispatch: 'msg -> unit
  GetVm: unit -> 'vm voption
  SetVm: 'vm voption -> unit
  GetCurrentModel: unit -> 'model
}

type SubModelDialogBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm> = {
  SubModelDialogData: SubModelDialogData<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm>
  Dispatch: 'msg -> unit
  WinRef: WeakReference<ContentDialog>
  PreventClose: bool ref
  GetVmWinState: unit -> WindowState<'vm>
  SetVmWinState: WindowState<'vm> -> unit
  GetCurrentModel: unit -> 'model
}

type SubModelWinBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm> = {
  SubModelWinData: SubModelWinData<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm>
  Dispatch: 'msg -> unit
  WinRef: WeakReference<Window>
  PreventClose: bool ref
  GetVmWinState: unit -> WindowState<'vm>
  SetVmWinState: WindowState<'vm> -> unit
  GetCurrentModel: unit -> 'model
}

type SubModelSeqUnkeyedBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm, 'vmCollection> =
  { SubModelSeqUnkeyedData: SubModelSeqUnkeyedData<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm, 'vmCollection>
    Dispatch: 'msg -> unit
    Vms: CollectionTarget<'vm, 'vmCollection>
    GetCurrentModel: unit -> 'model
  }

type SubModelSeqKeyedBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm, 'vmCollection, 'id when 'id : equality and 'id : not null> =
  { SubModelSeqKeyedData: SubModelSeqKeyedData<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm, 'vmCollection, 'id>
    Dispatch: 'msg -> unit
    Vms: CollectionTarget<'vm, 'vmCollection>
    GetCurrentModel: unit -> 'model
  }

  member b.FromId(id: 'id) =
    b.Vms.Enumerate ()
    |> Seq.cast
    |> Seq.tryFind (fun vm -> vm |> b.SubModelSeqKeyedData.VmToId |> (=) id)

type SelectedItemBinding<'bindingModel, 'bindingMsg, 'vm, 'id> = {
  FromId: 'id -> 'vm option
  VmToId: 'vm -> 'id
}

type SubModelSelectedItemBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 'vm, 'id> =
  { Get: 'model -> 'id voption
    Set: 'id voption -> 'model -> unit
    SubModelSeqBindingName: string
    SelectedItemBinding: SelectedItemBinding<'bindingModel, 'bindingMsg, 'vm, 'id>
  }

  member b.TypedGet(model: 'model) =
    b.Get model |> ValueOption.map (fun selectedId -> selectedId, b.SelectedItemBinding.FromId selectedId)

  member b.TypedSet(model: 'model, vm: 'vm voption) =
    let id = vm |> ValueOption.map b.SelectedItemBinding.VmToId
    b.Set id model


type BaseVmBinding<'model, 'msg, 't> =
  | OneWay of OneWayBinding<'model, 't>
  | OneWaySeq of OneWaySeqBinding<'model, 'msg, objnull, 't, obj>
  | OneWaySeqGrouped of OneWaySeqGroupedBinding<'model, 'msg, objnull, 't, obj, obj>
  | TwoWay of TwoWayBinding<'model, 't>
  | TwoWaySeq of TwoWaySeqBinding<'model, 'msg, objnull, 't, obj>
  | Cmd of cmd: Command
  | SubModel of SubModelBinding<'model, 'msg, objnull, objnull, 't>
  | SubModelDialog of SubModelDialogBinding<'model, 'msg, objnull, objnull, 't>
  | SubModelWin of SubModelWinBinding<'model, 'msg, objnull, objnull, 't>
  | SubModelSeqUnkeyed of SubModelSeqUnkeyedBinding<'model, 'msg, objnull, objnull, objnull, 't>
  | SubModelSeqKeyed of SubModelSeqKeyedBinding<'model, 'msg, objnull, objnull, objnull, 't, obj>
  | SubModelSelectedItem of SubModelSelectedItemBinding<'model, 'msg, objnull, objnull, 't, objnull>


type CachedBinding<'model, 'msg, 't> = {
  Binding: VmBinding<'model, 'msg, 't>
  GetCache: unit -> 't option
  SetCache: 't option -> unit
}

and ValidationBinding<'model, 'msg, 't> = {
  Binding: VmBinding<'model, 'msg, 't>
  Validate: 'model -> string list
  Errors: string list ref
}

and SubModelErrorsBinding<'model, 'msg, 't> = {
  Binding: VmBinding<'model, 'msg, 't>
  Counts: 'model -> bool
}

and LazyBinding<'model, 'msg, 'bindingModel, 'bindingMsg, 't> = {
  Binding: VmBinding<'bindingModel, 'bindingMsg, 't>
  Get: 'model -> 'bindingModel
  Equals: 'bindingModel -> 'bindingModel -> bool
}

and AlterMsgStreamBinding<'model, 'bindingModel, 'bindingMsg, 't> = {
  Binding: VmBinding<'bindingModel, 'bindingMsg, 't>
  Get: 'model -> 'bindingModel
}

/// Represents all necessary data used in an active binding.
and VmBinding<'model, 'msg, 't> =
  | BaseVmBinding of BaseVmBinding<'model, 'msg, 't>
  | Cached of CachedBinding<'model, 'msg, 't>
  | Validatation of ValidationBinding<'model, 'msg, 't>
  | SubModelErrors of SubModelErrorsBinding<'model, 'msg, 't>
  | Lazy of LazyBinding<'model, 'msg, objnull, objnull, 't>
  | AlterMsgStream of AlterMsgStreamBinding<'model, objnull, objnull, 't>

  with

    member this.AddCaching = let mutable cache = None in Cached { Binding = this; GetCache = (fun () -> cache); SetCache = fun c -> cache <- c }
    member this.AddValidation currentModel validate =
      { Binding = this
        Validate = validate
        Errors = currentModel |> validate |> ref }
      |> Validatation

module internal MapOutputType =
  let private baseCase (fOut: 'T -> 'b) (fIn: 'b -> 'T) (data: BaseVmBinding<'model, 'msg, 'T>) : BaseVmBinding<'model, 'msg, 'b> =
    match data with
    | OneWay b -> OneWay { OneWayData = { Get = b.OneWayData.Get >> fOut } }
    | Cmd b -> Cmd b
    | TwoWay b -> TwoWay { Get = b.Get >> fOut; Set = fIn >> b.Set }
    | OneWaySeq b -> OneWaySeq {
        OneWaySeqData = {
          Get = b.OneWaySeqData.Get
          CreateCollection = mapCreateCollection b.OneWaySeqData.CreateCollection (CollectionTarget.mapCollection fOut)
          GetId = b.OneWaySeqData.GetId
          ItemEquals = b.OneWaySeqData.ItemEquals }
        Values = b.Values |> CollectionTarget.mapCollection fOut }
    | OneWaySeqGrouped b -> OneWaySeqGrouped {
        OneWaySeqGroupedData = {
          Get = b.OneWaySeqGroupedData.Get
          GetKey = b.OneWaySeqGroupedData.GetKey
          CreateCollection = mapCreateCollectionGrouped b.OneWaySeqGroupedData.CreateCollection (GroupedCollectionTarget.mapCollection fOut)
          GetId = b.OneWaySeqGroupedData.GetId
          KeyComparer = b.OneWaySeqGroupedData.KeyComparer
          ItemEquals = b.OneWaySeqGroupedData.ItemEquals }
        Values = b.Values |> GroupedCollectionTarget.mapCollection fOut }
    | TwoWaySeq b -> TwoWaySeq {
        TwoWaySeqData = {
          Get = b.TwoWaySeqData.Get
          CreateCollection = mapCreateCollection b.TwoWaySeqData.CreateCollection (CollectionTarget.mapCollection fOut)
          GetId = b.TwoWaySeqData.GetId
          ItemEquals = b.TwoWaySeqData.ItemEquals
          Update = b.TwoWaySeqData.Update }
        Values = b.Values |> CollectionTarget.mapCollection fOut
        Update = b.Update
        SuspendUpdates = b.SuspendUpdates }
    | SubModel b -> SubModel {
        SubModelData = {
          GetModel = b.SubModelData.GetModel
          CreateViewModel = b.SubModelData.CreateViewModel >> fOut
          UpdateViewModel = (fun (vm,m) -> b.SubModelData.UpdateViewModel (fIn vm, m))
          ToMsg = b.SubModelData.ToMsg }
        Dispatch = b.Dispatch
        GetVm = b.GetVm >> ValueOption.map fOut
        SetVm = ValueOption.map fIn >> b.SetVm
        GetCurrentModel = b.GetCurrentModel }
    | SubModelDialog b -> SubModelDialog {
        SubModelDialogData = {
          GetState = b.SubModelDialogData.GetState
          CreateViewModel = b.SubModelDialogData.CreateViewModel >> fOut
          UpdateViewModel = (fun (vm,m) -> b.SubModelDialogData.UpdateViewModel (fIn vm, m))
          ToMsg = b.SubModelDialogData.ToMsg
          GetWindow = b.SubModelDialogData.GetWindow
          OnCloseRequested = b.SubModelDialogData.OnCloseRequested }
        Dispatch = b.Dispatch
        WinRef = b.WinRef
        PreventClose = b.PreventClose
        GetVmWinState = b.GetVmWinState >> WindowState.map fOut
        SetVmWinState = WindowState.map fIn >> b.SetVmWinState
        GetCurrentModel = b.GetCurrentModel }
    | SubModelWin b -> SubModelWin {
        SubModelWinData = {
          GetState = b.SubModelWinData.GetState
          CreateViewModel = b.SubModelWinData.CreateViewModel >> fOut
          UpdateViewModel = (fun (vm,m) -> b.SubModelWinData.UpdateViewModel (fIn vm, m))
          ToMsg = b.SubModelWinData.ToMsg
          GetWindow = b.SubModelWinData.GetWindow
          OnCloseRequested = b.SubModelWinData.OnCloseRequested }
        Dispatch = b.Dispatch
        WinRef = b.WinRef
        PreventClose = b.PreventClose
        GetVmWinState = b.GetVmWinState >> WindowState.map fOut
        SetVmWinState = WindowState.map fIn >> b.SetVmWinState
        GetCurrentModel = b.GetCurrentModel }
    | SubModelSeqUnkeyed b -> SubModelSeqUnkeyed {
        SubModelSeqUnkeyedData = {
          GetModels = b.SubModelSeqUnkeyedData.GetModels
          CreateViewModel = b.SubModelSeqUnkeyedData.CreateViewModel
          CreateCollection = mapCreateCollection b.SubModelSeqUnkeyedData.CreateCollection (CollectionTarget.mapCollection fOut)
          UpdateViewModel = b.SubModelSeqUnkeyedData.UpdateViewModel
          ToMsg = b.SubModelSeqUnkeyedData.ToMsg }
        Dispatch = b.Dispatch
        Vms = b.Vms |> CollectionTarget.mapCollection fOut
        GetCurrentModel = b.GetCurrentModel }
    | SubModelSeqKeyed b -> SubModelSeqKeyed {
        SubModelSeqKeyedData = {
          GetSubModels = b.SubModelSeqKeyedData.GetSubModels
          CreateViewModel = b.SubModelSeqKeyedData.CreateViewModel
          CreateCollection = mapCreateCollection b.SubModelSeqKeyedData.CreateCollection (CollectionTarget.mapCollection fOut)
          UpdateViewModel = b.SubModelSeqKeyedData.UpdateViewModel
          ToMsg = b.SubModelSeqKeyedData.ToMsg
          BmToId = b.SubModelSeqKeyedData.BmToId
          VmToId = b.SubModelSeqKeyedData.VmToId }
        Dispatch = b.Dispatch
        Vms = b.Vms |> CollectionTarget.mapCollection fOut
        GetCurrentModel = b.GetCurrentModel }
    | SubModelSelectedItem b -> SubModelSelectedItem {
        Get = b.Get
        Set = b.Set
        SubModelSeqBindingName = b.SubModelSeqBindingName
        SelectedItemBinding = {
          VmToId = fIn >> b.SelectedItemBinding.VmToId
          FromId = b.SelectedItemBinding.FromId >> Option.map fOut } }

  let rec private recursiveCase<'model, 'msg, 'T, 'b> (fOut: 'T -> 'b) (fIn: 'b -> 'T) (data: VmBinding<'model, 'msg, 'T>) : VmBinding<'model, 'msg, 'b> =
    match data with
    | BaseVmBinding b -> baseCase fOut fIn b |> BaseVmBinding
    | Cached b -> Cached {
        Binding = recursiveCase fOut fIn b.Binding
        GetCache = b.GetCache >> Option.map fOut
        SetCache = Option.map fIn >> b.SetCache
      }
    | AlterMsgStream b -> AlterMsgStream {
        Binding = recursiveCase fOut fIn b.Binding
        Get = b.Get
      }
    | Lazy b -> Lazy {
        Get = b.Get
        Binding = recursiveCase fOut fIn b.Binding
        Equals = b.Equals
      }
    | Validatation b -> Validatation {
        Binding = recursiveCase fOut fIn b.Binding
        Errors = b.Errors
        Validate = b.Validate
      }
    | SubModelErrors b -> SubModelErrors {
        Binding = recursiveCase fOut fIn b.Binding
        Counts = b.Counts
      }

  let boxVm b : VmBinding<_, _, objnull> = recursiveCase box LanguagePrimitives.IntrinsicFunctions.UnboxFast b
  let unboxVm b = recursiveCase LanguagePrimitives.IntrinsicFunctions.UnboxFast box b

type SubModelSelectedItemLast() =

  member _.Base(data: BaseBindingData<'model, 'msg, objnull>) : int =
    match data with
    | SubModelSelectedItemData _ -> 1
    | _ -> 0

  member this.Recursive<'model, 'msg when 'model : not null and 'msg : not null>(data: BindingData<'model, 'msg, objnull>) : int =
    match data with
    | BaseBindingData d -> this.Base d
    | CachingData d -> this.Recursive d
    | ValidationData d -> this.Recursive d.BindingData
    | SubModelErrorsData d -> this.Recursive d.BindingData
    | LazyData d -> this.Recursive d.BindingData
    | AlterMsgStreamData d -> this.Recursive d.BindingData

  member this.CompareBindingDatas() : BindingData<'model, 'msg, objnull> -> BindingData<'model, 'msg, objnull> -> int =
    fun a b -> this.Recursive(a) - this.Recursive(b)


/// The errors of the outermost validation of a binding, which include those of the validations inside it
type FirstValidationErrors() =

  member this.Recursive<'model, 'msg, 't>
      (binding: VmBinding<'model, 'msg, 't>)
      : string list ref voption =
    match binding with
    | BaseVmBinding _ -> ValueNone
    | Cached b -> this.Recursive b.Binding
    | Lazy b -> this.Recursive b.Binding
    | AlterMsgStream b -> this.Recursive b.Binding
    | SubModelErrors b -> this.Recursive b.Binding
    | Validatation b -> b.Errors |> ValueSome


type FuncsFromSubModelSeqKeyed() =

  member _.Base(binding: BaseVmBinding<'model, 'msg, 't>) : SelectedItemBinding<'T, 'b, 'c, obj> option =
    match binding with
    | SubModelSeqKeyed b ->
      { VmToId = box >> nonNull >> b.SubModelSeqKeyedData.VmToId
        FromId = b.FromId >> Option.map unbox }
      |> Some
    | _ -> None

  member this.Recursive<'model, 'msg, 't>
      (binding: VmBinding<'model, 'msg, 't>)
      : SelectedItemBinding<obj, obj, 't, obj> option =
    match binding with
    | BaseVmBinding b -> this.Base b
    | Cached b -> this.Recursive b.Binding
    | Validatation b -> this.Recursive b.Binding
    | SubModelErrors b -> this.Recursive b.Binding
    | Lazy b -> this.Recursive b.Binding
    | AlterMsgStream b -> this.Recursive b.Binding


/// The check of a sub-model binding that is marked to count the errors of its child view models.
type ChildErrorsCheck<'model> =
  { /// Tells whether the errors of the children count for a model of the view model.
    Counts: 'model -> bool
    /// Tells whether any child view model that the binding currently holds has errors.
    AnyChildHasErrors: unit -> bool
    /// <summary>
    /// What <see cref="Counts"/> returned for the current model; the view model sets it when its model changes.
    /// <see cref="INotifyDataErrorInfo.HasErrors"/> does not call <see cref="Counts"/>:
    /// below a <see cref="VmBinding.Lazy"/> or <see cref="VmBinding.AlterMsgStream"/> layer that boxes a struct model on every read.
    /// </summary>
    mutable Counted: bool }


/// <summary>
/// Finds the children of a sub-model binding that count in <see cref="INotifyDataErrorInfo.HasErrors"/>
/// and builds the check that tells whether the binding contributes errors to its view model.
/// </summary>
type SubModelErrorsCheck(loggingArgs: LoggingViewModelArgs, name: string) =

  // The view models of the F# list that the binding holds, copied once into an array:
  // the index of a list walks it from the head, its enumerator allocates, and a list never changes
  let mutable copiedList : objnull = null
  let mutable copy : obj array = Array.empty
  // The type of the collection that was last found not to be a list. It is not examined again:
  // GetGenericTypeDefinition allocates after every garbage collection, because its cache is held weakly
  let mutable otherType : objnull = null

  let withConstantTimeIndex (vms: IReadOnlyList<obj>) : IReadOnlyList<obj> =
    if obj.ReferenceEquals (vms, copiedList) then
      copy
    else
      let vmsType = vms.GetType ()
      if obj.ReferenceEquals (vmsType, otherType) then
        vms
      elif vmsType.IsGenericType && vmsType.GetGenericTypeDefinition() = typedefof<obj list> then
        copy <- Seq.toArray vms
        copiedList <- box vms
        copy
      else
        otherType <- box vmsType
        vms

  let isViewModelWithErrors (vm: obj) =
    match vm with
    | :? INotifyDataErrorInfo as errorInfo -> errorInfo.HasErrors
    | _ -> false

  // A child is a view model, or the collection of view models that SubModelT.seq creates
  let hasErrors (child: 'vm) =
    match box child with
    | :? INotifyDataErrorInfo as errorInfo -> errorInfo.HasErrors
    // Arrays, lists and ObservableCollection by index: an enumerator would allocate on every read of HasErrors
    | :? IReadOnlyList<obj> as readOnlyList ->
      let vms = withConstantTimeIndex readOnlyList
      let count = vms.Count
      let mutable i = 0
      while i < count && not (isViewModelWithErrors vms[i]) do
        i <- i + 1
      i < count
    // Other collections have no index. A lazy sequence is not a collection and is not read, because reading it can create view models
    | :? IReadOnlyCollection<obj> as vms -> Seq.exists isViewModelWithErrors vms
    | _ -> false

  // Counts of a marker below a Lazy or AlterMsgStream layer takes the model of that layer
  let belowLayer (get: 'model -> 'layerModel) (check: ChildErrorsCheck<'layerModel>) : ChildErrorsCheck<'model> =
    { Counts = get >> check.Counts
      AnyChildHasErrors = check.AnyChildHasErrors
      Counted = false }

  let anyHasErrors (vms: CollectionTarget<'vm, 'vmCollection>) () =
    // A loop over GetLength and GetAt: an enumerator would allocate on every read of HasErrors
    let length = vms.GetLength ()
    let mutable i = 0
    while i < length && not (hasErrors (vms.GetAt i)) do
      i <- i + 1
    i < length

  /// <summary>
  /// Tells whether any child view model that the binding currently holds has errors.
  /// <see cref="ValueNone"/> for a binding that creates no child view models.
  /// </summary>
  member _.Children<'model, 'msg, 't>(binding: BaseVmBinding<'model, 'msg, 't>) : (unit -> bool) voption =
    match binding with
    | SubModel b -> ValueSome (fun () -> match b.GetVm () with ValueSome vm -> hasErrors vm | ValueNone -> false)
    | SubModelDialog b -> ValueSome (fun () -> match b.GetVmWinState () with WindowState.Visible vm -> hasErrors vm | WindowState.Closed -> false)
    | SubModelWin b -> ValueSome (fun () -> match b.GetVmWinState () with WindowState.Visible vm -> hasErrors vm | WindowState.Closed -> false)
    | SubModelSeqUnkeyed b -> ValueSome (anyHasErrors b.Vms)
    | SubModelSeqKeyed b -> ValueSome (anyHasErrors b.Vms)
    | OneWay _
    | OneWaySeq _
    | OneWaySeqGrouped _
    | TwoWay _
    | TwoWaySeq _
    | Cmd _
    | SubModelSelectedItem _ -> ValueNone

  /// <summary>
  /// The check of the binding: <see cref="ValueNone"/> when the binding has no marker for sub-model errors.
  /// The check reads the current children on every call, so it never needs to be rebuilt when children come and go.
  /// </summary>
  member this.Recursive<'model, 'msg, 't>(binding: VmBinding<'model, 'msg, 't>) : ChildErrorsCheck<'model> voption =
    match binding with
    | BaseVmBinding _ -> ValueNone
    | Cached b -> this.Recursive b.Binding
    | Validatation b -> this.Recursive b.Binding
    | Lazy b -> this.Recursive<objnull, objnull, 't> b.Binding |> ValueOption.map (belowLayer b.Get)
    | AlterMsgStream b -> this.Recursive<objnull, objnull, 't> b.Binding |> ValueOption.map (belowLayer b.Get)
    | SubModelErrors b ->
      match this.Recursive b.Binding with
      | ValueSome inner ->
        ValueSome ({ Counts = (fun model -> b.Counts model && inner.Counts model)
                     AnyChildHasErrors = inner.AnyChildHasErrors
                     Counted = false } : ChildErrorsCheck<'model>)
      | ValueNone ->
        match this.ChildrenOf b.Binding with
        | ValueSome anyChildHasErrors ->
          ValueSome ({ Counts = b.Counts; AnyChildHasErrors = anyChildHasErrors; Counted = false } : ChildErrorsCheck<'model>)
        | ValueNone ->
          loggingArgs.log.LogError("[{BindingNameChain}] Binding {BindingName} is marked to count the errors of its child view models, but it creates none. The marker is ignored.", loggingArgs.nameChain, name)
          ValueNone

  member private this.ChildrenOf<'model, 'msg, 't>(binding: VmBinding<'model, 'msg, 't>) : (unit -> bool) voption =
    match binding with
    | BaseVmBinding b -> this.Children b
    | Cached b -> this.ChildrenOf b.Binding
    | Validatation b -> this.ChildrenOf b.Binding
    | SubModelErrors b -> this.ChildrenOf b.Binding
    | Lazy b -> this.ChildrenOf b.Binding
    | AlterMsgStream b -> this.ChildrenOf b.Binding


/// <summary>
/// Passes the notification of a child view model that its <see cref="INotifyDataErrorInfo.HasErrors"/> changed on to the parent view model.
/// The parent ignores it while it is constructing or updating itself,
/// because it announces <see cref="INotifyDataErrorInfo.HasErrors"/> when it is done.
/// </summary>
type ChildErrorsListener(suspended: bool) =
  let mutable suspended = suspended
  let mutable onChanged : unit -> unit = ignore

  /// <summary>
  /// <see langword="true"/> while the parent is constructing or updating itself.
  /// </summary>
  member _.Suspended
    with get () = suspended
    and set value = suspended <- value

  /// <summary>
  /// What the parent does when a child tells it that its <see cref="INotifyDataErrorInfo.HasErrors"/> changed.
  /// </summary>
  member _.OnChanged
    with set (handler: unit -> unit) = onChanged <- handler

  member _.Notify () =
    if not suspended then
      onChanged ()


/// <summary>
/// Marks a view model of this library: <c>DynamicViewModel</c>, <c>ViewModelBase</c> and its subclasses.
/// It has no members. A parent that counts the errors of a child checks for it
/// to choose which events of the child to listen to.
/// </summary>
/// <remarks>
/// <para>
/// A view model with this mark raises <see cref="INotifyPropertyChanged.PropertyChanged"/> for <c>HasErrors</c>
/// when the library changes its <see cref="INotifyDataErrorInfo.HasErrors"/>, and only once the value is final.
/// So a parent listens to that event only. A subclass that changes the value of its override in another way
/// raises the event itself.
/// </para>
/// <para>
/// An object without the mark promises nothing: it can raise only <see cref="INotifyDataErrorInfo.ErrorsChanged"/>.
/// So a parent listens to both events of it.
/// </para>
/// </remarks>
type IAnnouncesHasErrors =
  interface
  end


/// <summary>
/// The one subscriber of a child view model, for all parents that count its errors. The events of the child keep it,
/// and it holds the parents through <see cref="WeakReference{T}"/>: the application can keep a child view model
/// longer than its parents, and that child then keeps neither them nor a handler for each of them.
/// </summary>
type ChildErrorsRelay private () =

  // The relay of each child, for as long as the child lives
  static let relays = ConditionalWeakTable<obj, ChildErrorsRelay> ()

  static let isAlive (parent: WeakReference<ChildErrorsListener>) =
    let alive, _ = parent.TryGetTarget ()
    alive

  // Replaced and never changed, so a notification walks it without a copy, although a listener of it can add a parent
  let mutable parents : WeakReference<ChildErrorsListener> array = Array.empty

  // Adds the parent unless it is there already, and drops the parents that are gone
  member private _.Add (parent: ChildErrorsListener) =
    let alive = parents |> Array.filter isAlive
    let isThere =
      alive
      |> Array.exists (fun reference ->
        match reference.TryGetTarget () with
        | true, other -> obj.ReferenceEquals (other, parent)
        | _ -> false)
    parents <-
      if isThere then alive
      else [| yield! alive; yield WeakReference<ChildErrorsListener> parent |]

  member private _.Notify () =
    let current = parents
    let mutable gone = false
    for parent in current do
      match parent.TryGetTarget () with
      | true, listener -> listener.Notify ()
      | _ -> gone <- true
    if gone then
      parents <- parents |> Array.filter isAlive

  /// <summary>
  /// Subscribes to the events through which the child announces a change of <see cref="INotifyDataErrorInfo.HasErrors"/>.
  /// <see cref="IAnnouncesHasErrors"/> says which events they are.
  /// </summary>
  member private this.SubscribeTo (child: obj) =
    match child with
    | :? INotifyPropertyChanged as child ->
      child.PropertyChanged.Add (fun args ->
        // An empty or null name means that all properties changed
        if String.IsNullOrEmpty args.PropertyName || args.PropertyName = "HasErrors" then
          this.Notify ())
    | _ -> ()
    match child with
    // A view model of this library: PropertyChanged above is enough, and its ErrorsChanged must not be heard,
    // because it comes in the middle of an update, when HasErrors is not final yet. With ErrorsChanged heard:
    //   1. An update makes the model of the child invalid. The child raises ErrorsChanged,
    //      the parent reads HasErrors = true and announces it.
    //   2. A later handler in the same update changes what an override of HasErrors reads,
    //      so the child has no errors again.
    //   3. The update ends. HasErrors of the child is false, as before the update,
    //      so the child raises no PropertyChanged.
    // Nothing tells the parent to read again, and the view keeps showing errors that are not there.
    | :? IAnnouncesHasErrors -> ()
    // Any other object can raise ErrorsChanged only
    | :? INotifyDataErrorInfo as child -> child.ErrorsChanged.Add (fun _ -> this.Notify ())
    | _ -> ()

  /// <summary>
  /// Tells the parent from now on when the child announces a change of <see cref="INotifyDataErrorInfo.HasErrors"/>.
  /// The factory can return a view model again, and a parent that hears it already stays in the relay once.
  /// </summary>
  static member Connect (child: obj, parent: ChildErrorsListener) =
    match relays.TryGetValue child with
    | true, relay -> relay.Add parent
    | _ ->
      let relay = ChildErrorsRelay ()
      relay.Add parent
      // Before the subscription: an event of the child can run code of the application, which can connect the child again
      relays.Add (child, relay)
      relay.SubscribeTo child


/// <summary>
/// Gives the parent a way to hear when the <see cref="INotifyDataErrorInfo.HasErrors"/> of a child view model changes
/// outside of its own update: a static child view model creates a validated binding on the first read of its property.
/// </summary>
type SubModelErrorsSubscription(loggingArgs: LoggingViewModelArgs, name: string, parent: ChildErrorsListener) =

  let listenTo (vm: obj) = ChildErrorsRelay.Connect (vm, parent)

  // A child is a view model, or the collection of view models that SubModelT.seq creates
  let subscribe (child: 'vm) : 'vm =
    match box child with
    | :? INotifyDataErrorInfo as vm -> listenTo vm
    | :? IReadOnlyCollection<obj> as vms -> for vm in vms do listenTo vm
    | :? IEnumerable ->
      loggingArgs.log.LogError("[{BindingNameChain}] Binding {BindingName} is marked to count the errors of its child view models, but its factory returns a lazy sequence, which is not read. Return a collection such as an array or a list.", loggingArgs.nameChain, name)
    | _ -> ()
    child

  member _.Base<'model, 'msg, 't>(data: BaseBindingData<'model, 'msg, 't>) : BaseBindingData<'model, 'msg, 't> =
    match data with
    | SubModelData d -> SubModelData { d with CreateViewModel = d.CreateViewModel >> subscribe }
    | SubModelDialogData d -> SubModelDialogData { d with CreateViewModel = d.CreateViewModel >> subscribe }
    | SubModelWinData d -> SubModelWinData { d with CreateViewModel = d.CreateViewModel >> subscribe }
    | SubModelSeqUnkeyedData d -> SubModelSeqUnkeyedData { d with CreateViewModel = d.CreateViewModel >> subscribe }
    | SubModelSeqKeyedData d -> SubModelSeqKeyedData { d with CreateViewModel = d.CreateViewModel >> subscribe }
    | OneWayData _
    | OneWaySeqData _
    | OneWaySeqGroupedData _
    | TwoWayData _
    | TwoWaySeqData _
    | CmdData _
    | SubModelSelectedItemData _ -> data

  /// Wraps the creation of the view models in the binding data, so that every view model the binding creates, now and later, is subscribed.
  member this.Recursive<'model, 'msg, 't when 'msg : not null>(data: BindingData<'model, 'msg, 't>) : BindingData<'model, 'msg, 't> =
    match data with
    | BaseBindingData d -> this.Base d |> BaseBindingData
    | CachingData d -> this.Recursive d |> CachingData
    | ValidationData d -> ValidationData { d with BindingData = this.Recursive d.BindingData }
    | SubModelErrorsData d -> SubModelErrorsData { d with BindingData = this.Recursive d.BindingData }
    | LazyData d -> LazyData { d with BindingData = this.Recursive d.BindingData }
    | AlterMsgStreamData d -> AlterMsgStreamData { d with BindingData = this.Recursive d.BindingData }


type Initialize<'t>
      (loggingArgs: LoggingViewModelArgs,
       name: string,
       getFunctionsForSubModelSelectedItem: string -> SelectedItemBinding<obj, obj, 't, obj> voption,
       childErrors: ChildErrorsListener) =

  let { log = log
        logPerformance = logPerformance
        performanceLogThresholdMs = performanceLogThresholdMs
        nameChain = nameChain } =
    loggingArgs

  let measure x = x |> Helpers2.measure logPerformance LogLevel.Trace performanceLogThresholdMs name nameChain
  let measure2 x = x |> Helpers2.measure2 logPerformance LogLevel.Trace performanceLogThresholdMs name nameChain

  member _.Base<'model, 'msg when 'msg : not null>
      (initialModel: 'model,
       dispatch: Dispatch<'msg>,
       getRootModel: unit -> obj,
       getCurrentModel: unit -> 'model,
       binding: BaseBindingData<'model, 'msg, 't>)
      : BaseVmBinding<'model, 'msg, 't> option =
    match binding with
      | OneWayData d ->
          { OneWayData = d |> BindingData.OneWay.measureFunctions measure }
          |> OneWay
          |> Some
      | OneWaySeqData d ->
          { OneWaySeqData = d |> BindingData.OneWaySeq.measureFunctions measure measure measure2
            Values = d.CreateCollection getRootModel (unbox >> dispatch) (initialModel |> d.Get) }
          |> OneWaySeq
          |> Some
      | OneWaySeqGroupedData d ->
          { OneWaySeqGroupedData = d |> BindingData.OneWaySeqGrouped.measureFunctions measure measure measure2
            Values = d.CreateCollection (unbox >> dispatch) (initialModel |> d.Get) }
          |> OneWaySeqGrouped
          |> Some
      | TwoWayData d ->
          let d = d |> BindingData.TwoWay.measureFunctions measure measure
          { Get = d.Get
            Set = fun obj m -> d.Set obj m |> dispatch }
          |> TwoWay
          |> Some
      | TwoWaySeqData d ->
          let collectionTarget = d.CreateCollection getRootModel (unbox >> dispatch) (initialModel |> d.Get)
          let bindingData =
            { TwoWaySeqData = d |> BindingData.TwoWaySeq.measureFunctions measure measure measure2
              Values = collectionTarget
              Update = fun args m -> d.Update args m |> dispatch
              SuspendUpdates = false }
          match collectionTarget.GetCollection() :> objnull :?> INotifyCollectionChanged | null with
          | null -> ()
          | collection ->
            let onCollectionChanged _ args : unit = bindingData.ExecuteUpdate args (getCurrentModel ())
            collection.CollectionChanged.AddHandler (NotifyCollectionChangedEventHandler(onCollectionChanged))
          bindingData
          |> TwoWaySeq
          |> Some
      | CmdData d ->
          let d = d |> BindingData.Cmd.measureFunctions measure2 measure2
          let execute param = d.Exec param (getCurrentModel ()) |> ValueOption.iter dispatch
          let canExecute param = d.CanExec param (getCurrentModel ())
          let cmd = Command(execute, canExecute)
          cmd
          |> Cmd
          |> Some
      | SubModelData d ->
          let d = d |> BindingData.SubModel.measureFunctions measure measure measure measure2
          let toMsg = fun msg -> d.ToMsg (getCurrentModel ()) msg
          let chain = LoggingViewModelArgs.getNameChainFor nameChain name
          d.GetModel initialModel
          |> ValueOption.map (fun m -> ViewModelArgs.create m (toMsg >> dispatch) chain loggingArgs)
          |> ValueOption.map d.CreateViewModel
          |> (fun vm -> let mutable vm = vm in { SubModelData = d
                                                 Dispatch = dispatch
                                                 GetVm = (fun () -> vm)
                                                 SetVm = fun nvm -> vm <- nvm
                                                 GetCurrentModel = getCurrentModel
                                               })
          |> SubModel
          |> Some
      | SubModelDialogData d ->
          let d = d |> BindingData.SubModelDialog.measureFunctions measure measure measure measure2
          let toMsg = fun msg -> d.ToMsg (getCurrentModel ()) msg
          match d.GetState initialModel with
          | WindowState.Closed ->
              let mutable vmWinState = WindowState.Closed
              { SubModelDialogData = d
                Dispatch = dispatch
                WinRef = WeakReference<ContentDialog>(Unchecked.defaultof<ContentDialog>)
                PreventClose = ref true
                GetVmWinState = fun () -> vmWinState
                SetVmWinState = fun vmState -> vmWinState <- vmState
                GetCurrentModel = getCurrentModel
              }
          | WindowState.Visible m ->
              let chain = LoggingViewModelArgs.getNameChainFor nameChain name
              let args = ViewModelArgs.create m (toMsg >> dispatch) chain loggingArgs
              let vm = d.CreateViewModel args
              let winRef = WeakReference<ContentDialog>(Unchecked.defaultof<ContentDialog>)
              let preventClose = ref true
              log.LogTrace("[{BindingNameChain}] Creating visible window", chain)
              Helpers2.showNewDialog winRef d.GetWindow d.OnCloseRequested preventClose vm getCurrentModel dispatch
              let mutable vmWinState = WindowState.Visible vm
              { SubModelDialogData = d
                Dispatch = dispatch
                WinRef = winRef
                PreventClose = preventClose
                GetVmWinState = fun () -> vmWinState
                SetVmWinState = fun vm -> vmWinState <- vm
                GetCurrentModel = getCurrentModel
              }
          |> SubModelDialog
          |> Some
      | SubModelWinData d ->
          let d = d |> BindingData.SubModelWin.measureFunctions measure measure measure measure2
          let toMsg = fun msg -> d.ToMsg (getCurrentModel ()) msg
          match d.GetState initialModel with
          | WindowState.Closed ->
              let mutable vmWinState = WindowState.Closed
              { SubModelWinData = d
                Dispatch = dispatch
                WinRef = WeakReference<Window>(Unchecked.defaultof<Window>)
                PreventClose = ref true
                GetVmWinState = fun () -> vmWinState
                SetVmWinState = fun vmState -> vmWinState <- vmState
                GetCurrentModel = getCurrentModel
              }
          | WindowState.Visible m ->
              let chain = LoggingViewModelArgs.getNameChainFor nameChain name
              let args = ViewModelArgs.create m (toMsg >> dispatch) chain loggingArgs
              let vm = d.CreateViewModel args
              let winRef = WeakReference<Window>(Unchecked.defaultof<Window>)
              let preventClose = ref true
              log.LogTrace("[{BindingNameChain}] Creating visible window", chain)
              Helpers2.showNewWindow winRef d.GetWindow d.OnCloseRequested preventClose vm getCurrentModel dispatch
              let mutable vmWinState = WindowState.Visible vm
              { SubModelWinData = d
                Dispatch = dispatch
                WinRef = winRef
                PreventClose = preventClose
                GetVmWinState = fun () -> vmWinState
                SetVmWinState = fun vm -> vmWinState <- vm
                GetCurrentModel = getCurrentModel
              }
          |> SubModelWin
          |> Some
      | SubModelSeqUnkeyedData d ->
          let d = d |> BindingData.SubModelSeqUnkeyed.measureFunctions measure measure measure measure measure2
          let toMsg = fun msg -> d.ToMsg (getCurrentModel ()) msg
          let vms =
            let items =
              d.GetModels initialModel
              |> Seq.indexed
              |> Seq.map (fun (idx, m) ->
                   let chain = LoggingViewModelArgs.getNameChainForItem nameChain name (idx |> string)
                   let args = ViewModelArgs.create m (fun msg -> toMsg (idx, msg) |> dispatch) chain loggingArgs
                   d.CreateViewModel args)
            d.CreateCollection getRootModel (unbox >> dispatch) items
          { SubModelSeqUnkeyedData = d
            Dispatch = dispatch
            Vms = vms
            GetCurrentModel = getCurrentModel
          }
          |> SubModelSeqUnkeyed
          |> Some
      | SubModelSeqKeyedData d ->
          let d = d |> BindingData.SubModelSeqKeyed.measureFunctions measure measure measure measure measure2 measure measure
          let toMsg = fun msg -> d.ToMsg (getCurrentModel ()) msg
          let vms =
            let items =
              d.GetSubModels initialModel
              |> Seq.map (fun m ->
                   let mId = d.BmToId m
                   let chain = LoggingViewModelArgs.getNameChainForItem nameChain name (mId |> string)
                   let args = ViewModelArgs.create m (fun msg -> toMsg (mId, msg) |> dispatch) chain loggingArgs
                   d.CreateViewModel args)
            d.CreateCollection getRootModel (unbox >> dispatch) items
          { SubModelSeqKeyedData = d
            Dispatch = dispatch
            Vms = vms
            GetCurrentModel = getCurrentModel
          }
          |> SubModelSeqKeyed
          |> Some
      | SubModelSelectedItemData d ->
          let d = d |> BindingData.SubModelSelectedItem.measureFunctions measure measure2
          d.SubModelSeqBindingName
          |> getFunctionsForSubModelSelectedItem
          |> ValueOption.map (fun selectedItemBinding ->
              { Get = d.Get
                Set = fun obj m -> d.Set obj m |> dispatch
                SubModelSeqBindingName = d.SubModelSeqBindingName
                SelectedItemBinding = selectedItemBinding }
              |> SubModelSelectedItem)
          |> ValueOption.toOption

  member this.Recursive<'model, 'msg when 'msg : not null>
      (initialModel: 'model,
       dispatch: 'msg -> unit,
       getRootModel: unit -> obj,
       getCurrentModel: unit -> 'model,
       binding: BindingData<'model, 'msg, 't>)
      : VmBinding<'model, 'msg, 't> voption =
    voption {
      match binding with
      | BaseBindingData d ->
          let! b = this.Base(initialModel, dispatch, getRootModel, getCurrentModel, d)
          return BaseVmBinding b
      | CachingData d ->
          let! b = this.Recursive(initialModel, dispatch, getRootModel, getCurrentModel, d)
          return b.AddCaching
      | ValidationData d ->
          let d = d |> BindingData.Validation.measureFunctions measure
          let! b = this.Recursive(initialModel, dispatch, getRootModel, getCurrentModel, d.BindingData)
          // A view model reads the errors of the outermost validation only, so it carries those of the validations inside it
          let validate =
            match FirstValidationErrors().Recursive(b) with
            | ValueSome inner -> fun model -> inner.Value @ d.Validate model
            | ValueNone -> d.Validate
          return b.AddValidation initialModel validate
      | SubModelErrorsData d ->
          // Every view model that the binding creates, now and on later updates, tells the parent when its HasErrors changes
          let bindingData = SubModelErrorsSubscription(loggingArgs, name, childErrors).Recursive d.BindingData
          let! b = this.Recursive(initialModel, dispatch, getRootModel, getCurrentModel, bindingData)
          return { Binding = b; Counts = d.Counts } |> SubModelErrors
      | LazyData d ->
          let initialModel' = d.Get initialModel
          let getCurrentModel' : unit -> obj = getCurrentModel >> d.Get
          let dispatch' : obj -> unit = d.MapDispatch(getCurrentModel, dispatch)
          let d = d |> BindingData.Lazy.measureFunctions measure measure2 measure2
          let! b = this.Recursive(initialModel', dispatch', getRootModel, getCurrentModel', d.BindingData)
          return { Binding = b
                   Get = d.Get
                   Equals = d.Equals
                 } |> Lazy
      | AlterMsgStreamData d ->
          let initialModel' : obj = d.Get initialModel
          let getCurrentModel' : unit -> obj = getCurrentModel >> d.Get
          let dispatch' : obj -> unit = d.MapDispatch(getCurrentModel, dispatch)
          let! b = this.Recursive(initialModel', dispatch', getRootModel, getCurrentModel', d.BindingData)
          return { Binding = b
                   Get = d.Get
                 } |> AlterMsgStream
    }


/// Updates the binding and returns a list indicating what events to raise for this binding
type Update<'t>
    (loggingArgs: LoggingViewModelArgs,
     name: string) =

  let { log = log
        nameChain = nameChain } =
    loggingArgs

  member _.Base<'model, 'msg>
      (newModel: 'model,
       binding: BaseVmBinding<'model, 'msg, 't>) =
    match binding with
      | OneWay _
      | TwoWay _
      | SubModelSelectedItem _ -> [ PropertyChanged name ]
      | OneWaySeq b ->
          b.OneWaySeqData.Merge(b.Values, newModel)
          []
      | TwoWaySeq b ->
          b.SuspendUpdates <- true
          b.TwoWaySeqData.Merge(b.Values, newModel)
          b.SuspendUpdates <- false
          []
      | OneWaySeqGrouped b ->
          b.OneWaySeqGroupedData.Merge(b.Values, newModel)
          []
      | Cmd cmd -> [ CanExecuteChanged (name, cmd) ]
      | SubModel b ->
        let d = b.SubModelData
        match b.GetVm (), d.GetModel newModel with
        | ValueNone, ValueNone -> []
        | ValueSome _, ValueNone ->
            b.SetVm ValueNone
            [ PropertyChanged name ]
        | ValueNone, ValueSome m ->
            let toMsg = fun msg -> d.ToMsg (b.GetCurrentModel ()) msg
            let chain = LoggingViewModelArgs.getNameChainFor nameChain name
            let args = ViewModelArgs.create m (toMsg >> b.Dispatch) chain loggingArgs
            b.SetVm (ValueSome <| d.CreateViewModel(args))
            [ PropertyChanged name ]
        | ValueSome vm, ValueSome m ->
            d.UpdateViewModel (vm, m)
            []
      | SubModelDialog b ->
          let d = b.SubModelDialogData
          let winPropChain = LoggingViewModelArgs.getNameChainFor nameChain name
          let close () =
            b.PreventClose.Value <- false
            match b.WinRef.TryGetTarget () with
            | false, _ ->
                log.LogError("[{BindingNameChain}] Attempted to close dialog, but did not find dialog reference", winPropChain)
            | true, dlg ->

                log.LogTrace("[{BindingNameChain}] Closing dialog", winPropChain)
                b.WinRef.SetTarget (Unchecked.defaultof<ContentDialog>)
                (*
                 * The Dialog might be in the process of closing,
                 * so instead of immediately executing Dialog.Hide via DispatcherQueue.TryEnqueue,
                 * queue a call to Dialog.Hide via DispatcherQueue.TryEnqueue.
                 * https://github.com/elmish/Elmish.WPF/issues/330
                 *)
                dlg.DispatcherQueue.TryEnqueue(fun () -> dlg.Hide()) |> ignore

          let showNew vm =
            b.PreventClose.Value <- true
            Helpers2.showNewDialog b.WinRef d.GetWindow d.OnCloseRequested b.PreventClose vm

          let newVm model =
            let toMsg = fun msg -> d.ToMsg (b.GetCurrentModel ()) msg
            let chain = LoggingViewModelArgs.getNameChainFor nameChain name
            let args = ViewModelArgs.create model (toMsg >> b.Dispatch) chain loggingArgs
            d.CreateViewModel args

          match b.GetVmWinState(), d.GetState newModel with
          | WindowState.Closed, WindowState.Closed ->
              []
          | WindowState.Visible vm, WindowState.Visible m ->
              d.UpdateViewModel (vm, m)
              []
          | WindowState.Visible _, WindowState.Closed ->
              close ()
              b.SetVmWinState WindowState.Closed
              [ PropertyChanged name ]
          | WindowState.Closed, WindowState.Visible m ->
              let vm = newVm m
              log.LogTrace("[{BindingNameChain}] Creating visible dialog", winPropChain)
              showNew vm b.GetCurrentModel b.Dispatch
              b.SetVmWinState (WindowState.Visible vm)
              [ PropertyChanged name ]
      | SubModelWin b ->
          let d = b.SubModelWinData
          let winPropChain = LoggingViewModelArgs.getNameChainFor nameChain name
          let close () =
            b.PreventClose.Value <- false
            match b.WinRef.TryGetTarget () with
            | false, _ ->
                log.LogError("[{BindingNameChain}] Attempted to close window, but did not find window reference", winPropChain)
            | true, w ->

                log.LogTrace("[{BindingNameChain}] Closing window", winPropChain)
                b.WinRef.SetTarget (Unchecked.defaultof<Window>)
                (*
                 * The Window might be in the process of closing,
                 * so instead of immediately executing Window.Close via DispatcherQueue.TryEnqueue,
                 * queue a call to Window.Close via DispatcherQueue.TryEnqueue.
                 * https://github.com/elmish/Elmish.WPF/issues/330
                 *)
                w.DispatcherQueue.TryEnqueue(fun () -> w.Close()) |> ignore

          let showNew vm =
            b.PreventClose.Value <- true
            Helpers2.showNewWindow b.WinRef d.GetWindow d.OnCloseRequested b.PreventClose vm

          let newVm model =
            let toMsg = fun msg -> d.ToMsg (b.GetCurrentModel ()) msg
            let chain = LoggingViewModelArgs.getNameChainFor nameChain name
            let args = ViewModelArgs.create model (toMsg >> b.Dispatch) chain loggingArgs
            d.CreateViewModel args

          match b.GetVmWinState(), d.GetState newModel with
          | WindowState.Closed, WindowState.Closed ->
              []
          | WindowState.Visible vm, WindowState.Visible m ->
              d.UpdateViewModel (vm, m)
              []
          | WindowState.Visible _, WindowState.Closed ->
              close ()
              b.SetVmWinState WindowState.Closed
              [ PropertyChanged name ]
          | WindowState.Closed, WindowState.Visible m ->
              let vm = newVm m
              log.LogTrace("[{BindingNameChain}] Creating visible window", winPropChain)
              showNew vm b.GetCurrentModel b.Dispatch
              b.SetVmWinState (WindowState.Visible vm)
              [ PropertyChanged name ]
      | SubModelSeqUnkeyed b ->
          let d = b.SubModelSeqUnkeyedData
          let create m idx =
            let chain = LoggingViewModelArgs.getNameChainForItem nameChain name (idx |> string)
            let args = ViewModelArgs.create m (fun msg -> d.ToMsg (b.GetCurrentModel ()) (idx, msg) |> b.Dispatch) chain loggingArgs
            d.CreateViewModel args
          let update vm m = d.UpdateViewModel (vm, m)
          Merge.unkeyed create update b.Vms (d.GetModels newModel)
          []
      | SubModelSeqKeyed b ->
          let d = b.SubModelSeqKeyedData
          let create m id =
            let chain = LoggingViewModelArgs.getNameChainForItem nameChain name (id |> string)
            let args = ViewModelArgs.create m (fun msg -> d.ToMsg (b.GetCurrentModel ()) (id, msg) |> b.Dispatch) chain loggingArgs
            d.CreateViewModel args
          let update vm m = d.UpdateViewModel (vm, m)
          let newSubModels = newModel |> d.GetSubModels |> Seq.toArray
          try
            d.MergeKeyed(create, update, b.Vms, newSubModels)
          with
            | :? DuplicateIdException as e ->
              let messageTemplate = "[{BindingNameChain}] In the {SourceOrTarget} sequence of the binding {BindingName}, the elements at indices {Index1} and {Index2} have the same ID {ID}. To avoid this problem, the elements will be merged without using IDs."
              log.LogError(messageTemplate, nameChain, e.SourceOrTarget, name, e.Index1, e.Index2, e.Id)
              let create m _ = create m (d.BmToId m)
              Merge.unkeyed create update b.Vms newSubModels
          []

  member this.Recursive<'model, 'msg>
      (currentModel: 'model,
       newModel: 'model,
       binding: VmBinding<'model, 'msg, 't>)
      : UpdateData list =
    match binding with
      | BaseVmBinding b -> this.Base(newModel, b)
      | Cached b ->
          let updates = this.Recursive(currentModel, newModel, b.Binding)
          updates
          |> List.filter UpdateData.isPropertyChanged
          |> List.iter (fun _ -> b.SetCache None)
          updates
      | Validatation b ->
          let updates = this.Recursive(currentModel, newModel, b.Binding)
          let newErrors = b.Validate newModel
          // A validation inside this one can announce a change. What counts is a change of the combined errors
          let announced = updates |> List.exists UpdateData.isErrorsChanged
          if b.Errors.Value = newErrors then
            if announced then updates |> List.filter (UpdateData.isErrorsChanged >> not) else updates
          else
            b.Errors.Value <- newErrors
            if announced then updates else ErrorsChanged name :: updates
      | SubModelErrors b -> this.Recursive(currentModel, newModel, b.Binding)
      | Lazy b ->
          let currentModel' = currentModel |> b.Get
          let newModel' = newModel |> b.Get
          if b.Equals currentModel' newModel' then
            []
          else
            this.Recursive(currentModel', newModel', b.Binding)
      | AlterMsgStream b ->
          this.Recursive(currentModel |> b.Get, b.Get newModel, b.Binding)


type [<Struct>] Get<'t>(nameChain: string) =

  member this.Base (model: 'model, binding: BaseVmBinding<'model, 'msg, 't>) =
    match binding with
    | OneWay { OneWayData = d } -> d.Get model |> Ok
    | TwoWay b -> b.Get model |> Ok
    | OneWaySeq { Values = vals } -> vals.GetCollection () |> Ok
    | OneWaySeqGrouped { Values = vals } -> vals.GetCollection () |> Ok
    | TwoWaySeq { Values = vals } -> vals.GetCollection () |> Ok
    | Cmd cmd -> cmd |> unbox |> Ok
    | SubModel { GetVm = getvm } -> getvm() |> ValueOption.toNull |> Result.mapError GetError.ToNullError
    | SubModelDialog { GetVmWinState = getvm } ->
        getvm()
        |> WindowState.toValueOption
        |> ValueOption.toNull
        |> Result.mapError GetError.ToNullError
    | SubModelWin { GetVmWinState = getvm } ->
        getvm()
        |> WindowState.toValueOption
        |> ValueOption.toNull
        |> Result.mapError GetError.ToNullError
    | SubModelSeqUnkeyed { Vms = vms }
    | SubModelSeqKeyed { Vms = vms } -> vms.GetCollection () |> Ok
    | SubModelSelectedItem b ->
        let toResult nameChain binding viewModel =
            match viewModel with
            | ValueNone -> ValueNone |> Ok // deselecting successful
            | ValueSome (itemId, mVm) ->
                match mVm with
                | Some vm -> vm |> ValueSome |> Ok // selecting successful
                | None -> // selecting failed
                    { NameChain = nameChain
                      SubModelSeqBindingName = binding.SubModelSeqBindingName
                      Id = itemId |> nonNull |> string }
                    |> GetError.SubModelSelectedItem
                    |> Error
        b.TypedGet model
        |> toResult nameChain b
        |> Result.bind (ValueOption.toNull >> Result.mapError GetError.ToNullError)

  member this.Recursive<'model, 'msg>
      (model: 'model,
       binding: VmBinding<'model, 'msg, 't>)
      : Result<'t, GetError> =
    match binding with
    | BaseVmBinding b -> this.Base(model, b)
    | Cached b ->
        match b.GetCache() with
        | Some v -> v |> Ok
        | None ->
            let x = this.Recursive(model, b.Binding)
            x |> Result.iter (fun v -> b.SetCache (Some v))
            x
    | Validatation b -> this.Recursive(model, b.Binding)
    | SubModelErrors b -> this.Recursive(model, b.Binding)
    | Lazy b -> this.Recursive(b.Get model, b.Binding)
    | AlterMsgStream b -> this.Recursive(b.Get model, b.Binding)


type [<Struct>] Set<'t>(value: 't) =

  member _.Base(model: 'model, binding: BaseVmBinding<'model, 'msg, 't>) =
    match binding with
    | TwoWay b ->
        b.Set value model
        true
    | SubModelSelectedItem b ->
        b.TypedSet(model, ValueOption.ofNull value)
        true
    | OneWay _
    | OneWaySeq _
    | TwoWaySeq _
    | OneWaySeqGrouped _
    | Cmd _
    | SubModel _
    | SubModelDialog _
    | SubModelWin _
    | SubModelSeqUnkeyed _
    | SubModelSeqKeyed _ ->
        false

  member this.Recursive<'model, 'msg>(model: 'model, binding: VmBinding<'model, 'msg, 't>) : bool =
    match binding with
    | BaseVmBinding b -> this.Base(model, b)
    | Cached b ->
        // UpdateModel changes the model,
        // but Set only dispatches a message,
        // so don't clear the cache here
        this.Recursive<'model, 'msg>(model, b.Binding)
    | Validatation b -> this.Recursive<'model, 'msg>(model, b.Binding)
    | SubModelErrors b -> this.Recursive<'model, 'msg>(model, b.Binding)
    | Lazy b -> this.Recursive<objnull, objnull>(b.Get model, b.Binding)
    | AlterMsgStream b -> this.Recursive<objnull, objnull>(b.Get model, b.Binding)
