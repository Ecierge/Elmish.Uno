module Elmish.Uno.Samples.SubModelErrors.Program

open System
open Serilog.Extensions.Logging
open Elmish
open Elmish.Uno


module NameForm =

  type Model = { Name: string }

  type Msg = SetName of string

  let initial = { Name = "" }

  let update (SetName name) (m: Model) = { m with Name = name }

  let errorsOnName name =
    if String.IsNullOrWhiteSpace name then
      [ "The name is required" ]
    else
      []


type NameViewModel (args) =
  inherit ViewModelBase<NameForm.Model, NameForm.Msg>(args)

  let nameBinding =
    Binding.TwoWayT.id
    >> Binding.addValidation NameForm.errorsOnName
    >> Binding.mapModel (fun (m: NameForm.Model) -> m.Name)
    >> Binding.mapMsg NameForm.SetName

  member _.Name
    with get () = base.Get() nameBinding
    and set v = base.Set(v) nameBinding


module Booking =

  type Model =
    { Guest: NameForm.Model
      IsBusinessTrip: bool
      Company: NameForm.Model }

  type Msg =
    | GuestMsg of NameForm.Msg
    | SetBusinessTrip of bool
    | CompanyMsg of NameForm.Msg

  let init () =
    { Guest = NameForm.initial
      IsBusinessTrip = false
      Company = NameForm.initial }

  let update msg m =
    match msg with
    | GuestMsg msg -> { m with Guest = NameForm.update msg m.Guest }
    | SetBusinessTrip isBusinessTrip -> { m with IsBusinessTrip = isBusinessTrip }
    | CompanyMsg msg -> { m with Company = NameForm.update msg m.Company }


type BookingViewModel (args) =
  inherit ViewModelBase<Booking.Model, Booking.Msg>(args)

  // The errors of the child view model count in HasErrors of this one
  let guestBinding =
    Binding.SubModelT.req NameViewModel
    >> Binding.mapModel (fun (m: Booking.Model) -> m.Guest)
    >> Binding.mapMsg Booking.GuestMsg
    >> Binding.addSubModelErrors

  // The company keeps its errors all the time, but they count only for a business trip
  let companyBinding =
    Binding.SubModelT.req NameViewModel
    >> Binding.mapModel (fun (m: Booking.Model) -> m.Company)
    >> Binding.mapMsg Booking.CompanyMsg
    >> Binding.addSubModelErrorsWhen (fun (m: Booking.Model) -> m.IsBusinessTrip)

  let isBusinessTripBinding =
    Binding.TwoWayT.id
    >> Binding.mapModel (fun (m: Booking.Model) -> m.IsBusinessTrip)
    >> Binding.mapMsg Booking.SetBusinessTrip

  member _.Guest = base.Get() guestBinding
  member _.Company = base.Get() companyBinding

  member _.IsBusinessTrip
    with get () = base.Get() isBusinessTripBinding
    and set v = base.Set(v) isBusinessTripBinding


[<CompiledName("Program")>]
let program =
  UnoProgram.mkSimpleT Booking.init Booking.update (fun args -> BookingViewModel args :> IViewModel<_, _>)
  |> UnoProgram.withLogger (new SerilogLoggerFactory(logger))
