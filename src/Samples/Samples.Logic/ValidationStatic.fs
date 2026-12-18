module Elmish.Uno.Samples.ValidationStatic.Program

open System
open Serilog.Extensions.Logging
open Elmish
open Elmish.Uno


type Model =
  { Password: string
    Confirmation: string }

type Msg =
  | SetPassword of string
  | SetConfirmation of string

let init () =
  { Password = ""
    Confirmation = "" }

let update msg m =
  match msg with
  | SetPassword password -> { m with Password = password }
  | SetConfirmation confirmation -> { m with Confirmation = confirmation }

let errorsOnPassword password =
  if String.IsNullOrEmpty password then
    [ "The password is required" ]
  else
    []

// A rule across two properties, so it belongs to the model as a whole
let errorsOnDifferentPasswords m =
  if m.Password <> m.Confirmation then
    [ "The passwords are different" ]
  else
    []


type PasswordViewModel (args) as vm =
  inherit ViewModelBase<Model, Msg>(args)

  // At most once, from the constructor
  do vm.AddEntityValidation errorsOnDifferentPasswords

  let passwordBinding =
    Binding.TwoWayT.id
    >> Binding.addValidation errorsOnPassword
    >> Binding.mapModel (fun m -> m.Password)
    >> Binding.mapMsg SetPassword

  let confirmationBinding =
    Binding.TwoWayT.id
    >> Binding.mapModel (fun m -> m.Confirmation)
    >> Binding.mapMsg SetConfirmation

  member _.Password
    with get () = base.Get() passwordBinding
    and set v = base.Set(v) passwordBinding

  member _.Confirmation
    with get () = base.Get() confirmationBinding
    and set v = base.Set(v) confirmationBinding


[<CompiledName("Program")>]
let program =
  UnoProgram.mkSimpleT init update (fun args -> PasswordViewModel args :> IViewModel<_, _>)
  |> UnoProgram.withLogger (new SerilogLoggerFactory(logger))
