[<AutoOpen>]
module AutoOpen

open System
open System.ComponentModel

open Microsoft.Extensions.Logging
open Hedgehog.FSharp

open Elmish.Uno
open Elmish.Uno.BindingVmHelpers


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
  GC.Collect ()
  let before = GC.GetAllocatedBytesForCurrentThread ()
  action ()
  GC.GetAllocatedBytesForCurrentThread () - before


/// Collects the messages of the errors that a view model logs.
type internal ErrorLogger() =
  let errors = ResizeArray<string>()

  member _.Errors = errors

  interface ILogger with
    member _.BeginScope<'TState when 'TState : not null>(_state: 'TState) : IDisposable | null = null
    member _.IsEnabled _ = true
    member _.Log<'TState>(logLevel, _eventId, state: 'TState, ex: exn | null, formatter: Func<'TState, exn | null, string>) =
      if logLevel = LogLevel.Error then
        errors.Add (formatter.Invoke (state, ex))


/// The model of a view model in the tests of errors
[<Struct>]
type Validity =
  | Valid
  | Invalid of Error: string


module Validity =

  /// The error of a model, as the validation of a two-way binding returns it
  let tryError validity =
    match validity with
    | Valid -> ValueNone
    | Invalid error -> ValueSome error

  /// The errors of a model, as the validation of a binding returns them
  let errors validity =
    match validity with
    | Valid -> []
    | Invalid error -> [ error ]


/// The model of a view model whose two validations have to pass or fail independently
type internal ValidityPair = { First: Validity; Second: Validity }


/// The model of a view model in the tests of entity-level errors: a period whose start must not be later than its end
type Period =
  { Start: int
    End: int }


module Period =

  /// The errors of a period, as the entity-level validation returns them
  let errors period =
    if period.Start > period.End then [ "the start must not be later than the end" ] else []


/// The values of HasErrors that a listener reads, one for each PropertyChanged of it.
/// Subscribe before other listeners: they can change the value while they handle the event.
let internal hasErrorsAnnouncements (vm: obj) =
  let errorInfo = vm :?> INotifyDataErrorInfo
  let announced = ResizeArray<bool> ()
  (vm :?> INotifyPropertyChanged).PropertyChanged.Add (fun e ->
    if e.PropertyName = "HasErrors" then
      announced.Add errorInfo.HasErrors)
  announced


/// The entity-level errors that a listener reads, one list for each ErrorsChanged with an empty name.
let internal entityErrorsAnnouncements (vm: obj) =
  let errorInfo = vm :?> INotifyDataErrorInfo
  let announced = ResizeArray<string list> ()
  errorInfo.ErrorsChanged.Add (fun e ->
    if e.PropertyName = "" then
      announced.Add (errorInfo.GetErrors "" |> Seq.cast<string> |> Seq.toList))
  announced


/// The two sub-model bindings that show their child in a window of its own.
type WindowKind =
  | Window = 0
  | Dialog = 1


/// A window or dialog binding that is closed while the model has no value, and whose child otherwise has that value.
/// A test cannot show a window or a dialog, so asking the application for one fails.
let internal windowChild
    (kind: WindowKind)
    (createViewModel: ViewModelArgs<Validity, 'bindingMsg> -> #IViewModel<Validity, 'bindingMsg>)
    name
    : Binding<Validity voption, string> =
  let getState model =
    match model with
    | ValueSome childModel -> WindowState.Visible childModel
    | ValueNone -> WindowState.Closed
  let toMsg _ _ = ""
  let onCloseRequested _ = ValueNone
  match kind with
  | WindowKind.Window ->
    Binding.SubModelWinT.create getState createViewModel toMsg (fun _ _ -> failwith "A test cannot show a window") onCloseRequested name
    |> Binding.boxT
  | _ ->
    Binding.SubModelDialogT.create getState createViewModel toMsg (fun _ _ -> failwith "A test cannot show a dialog") onCloseRequested name
    |> Binding.boxT


/// Puts a child into a window or dialog binding whose errors count, as the update that opens it does, but shows nothing.
/// The binding creates the child, so the view model listens to it as it does to the child of a shown window.
let internal openWithoutShowing (vm: DynamicViewModel<Validity voption, string>) name (childModel: Validity) =
  let args = ViewModelArgs.create (box childModel) ignore name LoggingViewModelArgs.none
  match vm.Bindings[name] with
  | SubModelErrors { Binding = BaseVmBinding (SubModelWin b) } ->
    let child = b.SubModelWinData.CreateViewModel args
    b.SetVmWinState (WindowState.Visible child)
    nonNull child
  | SubModelErrors { Binding = BaseVmBinding (SubModelDialog b) } ->
    let child = b.SubModelDialogData.CreateViewModel args
    b.SetVmWinState (WindowState.Visible child)
    nonNull child
  | _ -> failwith $"{name} is not a window or dialog binding whose errors count"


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
