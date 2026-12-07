module Elmish.Uno.Tests.BindingTests

open Hedgehog
open Hedgehog.FSharp
open Hedgehog.Xunit
open Swensen.Unquote

open Elmish.Uno


[<AutoOpen>]
module internal Helpers =

  let fail _ = failwith "Placeholder function was invoked"
  let fail2 _ _ = failwith "Placeholder function was invoked"

  let rec getBaseBindingData = function
    | BaseBindingData d -> d
    | CachingData d -> getBaseBindingData d
    | ValidationData d -> getBaseBindingData d.BindingData
    | LazyData d ->
        d.BindingData
        |> BindingData.mapModel d.Get
        |> BindingData.mapMsgWithModel d.Set
        |> getBaseBindingData
    | AlterMsgStreamData _ -> raise (System.NotSupportedException()) // hack: reasonable because this is test code and the tests don't currently use this case

  let getOneWayData f =
    match getBaseBindingData (f "").Data with
    | OneWayData d -> d
    | _ -> failwith "Incorrect binding"

  let getOneWaySeqData f =
    match getBaseBindingData (f "").Data with
    | OneWaySeqData d -> d
    | _ -> failwith "Incorrect binding"

  let getTwoWayData f =
    match getBaseBindingData (f "").Data with
    | TwoWayData d -> d
    | _ -> failwith "Incorrect binding"

  let getCmdData f =
    match getBaseBindingData (f "").Data with
    | CmdData d -> d
    | _ -> failwith "Incorrect binding"

  let getSubModelData f =
    match getBaseBindingData (f "").Data with
    | SubModelData d -> d
    | _ -> failwith "Incorrect binding"

  let getSubModelSeqKeyedData f =
    match getBaseBindingData (f "").Data with
    | SubModelSeqKeyedData d -> d
    | _ -> failwith "Incorrect binding"

  let getSubModelSelectedItemData f =
    match getBaseBindingData (f "").Data with
    | SubModelSelectedItemData d -> d
    | _ -> failwith "Incorrect binding"

  let getValidationData f =
    match f "" with
    | { Data = ValidationData d } -> d
    | _ -> failwith "Incorrect binding"



module oneWay =


  [<Property>]
  let ``sets the correct binding name`` (bindingName: string) =
    let binding = bindingName |> Binding.OneWay.id
    test <@ binding.Name = bindingName @>


  [<Property>]
  let ``final get returns value from original get`` (x: int) =
    let get = string<int>
    let d = Binding.oneWay(get) |> getOneWayData

    test <@ d.Get x |> unbox = get x @>


module oneWayOpt =


  module option =


    [<Property>]
    let ``when original get returns Some, final get returns the inner value`` (x: int) =
      let get = string >> Some
      let d = Binding.oneWayOpt(get) |> getOneWayData

      test <@ d.Get x |> unbox = (get x).Value @>


    [<Property>]
    let ``when original get returns None, final get returns null`` (x: int) =
      let get _ = None
      let d = Binding.oneWayOpt(get) |> getOneWayData

      test <@ isNull (d.Get x) @>



  module voption =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.oneWayOpt((fail: _ -> _ voption))
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``when original get returns ValueSome, final get returns the inner value`` (x: int) =
      let get = string >> ValueSome
      let d = Binding.oneWayOpt(get) |> getOneWayData

      test <@ d.Get x |> unbox = (get x).Value @>


    [<Property>]
    let ``when original get returns ValueNone, final get returns null`` (x: int) =
      let get _ = ValueNone
      let d = Binding.oneWayOpt(get) |> getOneWayData

      test <@ isNull (d.Get x) @>



module oneWaySeq =


  [<Property>]
  let ``sets the correct binding name`` (bindingName: string) =
    let binding = bindingName |> Binding.oneWaySeq(fail, fail2, fail)
    test <@ binding.Name = bindingName @>


  [<Property>]
  let ``final get returns value from original get`` (x: int) =
    let get (i: int) = Seq.singleton i
    let d = Binding.OneWaySeq.create get fail2 fail Static |> getOneWaySeqData

    test <@ d.Get x |> Seq.map unbox |> Seq.toList = (get x |> Seq.toList) @>


  [<Property>]
  let ``final getId returns value from original getId`` (x: int) =
    let getId = string<int>
    let d = Binding.oneWaySeq(fail, fail2, getId) |> getOneWaySeqData

    test <@ d.GetId (box x) |> unbox = getId x @>


  [<Property>]
  let ``final itemEquals returns value from original itemEquals`` (x: int) (y: int) =
    let itemEquals : int -> int -> bool = (=)
    let d = Binding.oneWaySeq(fail, itemEquals, fail) |> getOneWaySeqData

    test <@ d.ItemEquals (box x) (box y) = itemEquals x y @>



module oneWaySeqLazy =


  [<Property>]
  let ``sets the correct binding name`` (bindingName: string) =
    let binding = bindingName |> Binding.oneWaySeqLazy(fail, fail2, fail, fail2, fail)
    test <@ binding.Name = bindingName @>


  [<Property>]
  let ``final getId returns value from original getId`` (x: int) =
    let getId = string<int>
    let d = Binding.oneWaySeqLazy(fail, fail2, fail, fail2, getId) |> getOneWaySeqData

    test <@ d.GetId (box x) |> unbox = getId x @>


  [<Property>]
  let ``final itemEquals returns value from original itemEquals`` (x: int) (y: int) =
    let itemEquals : int -> int -> bool = (=)
    let d = Binding.oneWaySeqLazy(fail, fail2, fail, itemEquals, fail) |> getOneWaySeqData

    test <@ d.ItemEquals (box x) (box y) = itemEquals x y @>



module twoWay =


  module setModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.TwoWay.id
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final get returns value from original get`` (x: int) =
      let get = string<int>
      let d = Binding.twoWay(get, fail2) |> getTwoWayData

      test <@ d.Get x |> unbox = get x @>


    [<Property>]
    let ``final set returns value from original set`` (m: int) (p: string) =
      let set (p: string) (m: int) = p + string m
      let d = Binding.twoWay((fun _ -> ""), set) |> getTwoWayData

      test <@ d.Set (p :> objnull) m |> unbox = set p m @>



  module noSetModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.twoWay(fail, (fail: string -> int))
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final get returns value from original get`` (x: int) =
      let get = string<int>
      let d = Binding.twoWay(get, (fail: string -> int)) |> getTwoWayData

      test <@ d.Get x |> unbox = get x @>


    [<Property>]
    let ``final set returns value from original set`` (m: int) (p: string) =
      let set (p: string) = p + p
      let d = Binding.twoWay((fun _ -> ""), set) |> getTwoWayData

      test <@ d.Set (p :> objnull) m |> unbox = set p @>



module twoWayOpt =


  module option_setModel =


    [<Property>]
    let ``when original get returns Some, final get returns the inner value`` (x: int) =
      let get = string >> Some
      let d = Binding.twoWayOpt(get, fail2) |> getTwoWayData

      test <@ d.Get x |> unbox = (get x).Value @>


    [<Property>]
    let ``when original get returns None, final get returns null`` (x: int) =
      let get _ = None
      let d = Binding.twoWayOpt(get, fail2) |> getTwoWayData

      test <@ isNull (d.Get x) @>


    [<Property>]
    let ``when final set receives a non-null value, original get receives Some`` (m: int) (p: string) =
      let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) m @>


    [<Property>]
    let ``when final set receives null, original get receives None`` (m: int) =
      let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone m @>



  module voption_setModel =


    [<Property>]
    let ``when original get returns ValueSome, final get returns the inner value`` (x: int) =
      let get = string >> ValueSome
      let d = Binding.twoWayOpt(get, fail2) |> getTwoWayData

      test <@ d.Get x |> unbox = (get x).Value @>


    [<Property>]
    let ``when original get returns ValueNone, final get returns null`` (x: int) =
      let get _ = ValueNone
      let d = Binding.twoWayOpt(get, fail2) |> getTwoWayData

      test <@ isNull (d.Get x) @>


    [<Property>]
    let ``when final set receives a non-null value, original get receives ValueSome`` (m: int) (p: string) =
      let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) m @>


    [<Property>]
    let ``when final set receives null, original get receives ValueNone`` (m: int) =
      let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone m @>



  module option_noSetModel =


    [<Property>]
    let ``when original get returns Some, final get returns the inner value`` (x: int) =
      let get = string >> Some
      let d = Binding.twoWayOpt(get, (fail: _ option -> int)) |> getTwoWayData

      test <@ d.Get x |> unbox = (get x).Value @>


    [<Property>]
    let ``when original get returns None, final get returns null`` (x: int) =
      let get _ = None
      let d = Binding.twoWayOpt(get, (fail: _ option -> int)) |> getTwoWayData

      test <@ isNull (d.Get x) @>


    [<Property>]
    let ``when final set receives a non-null value, original get receives Some`` (m: int) (p: string) =
      let set (p: string voption) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) @>


    [<Property>]
    let ``when final set receives null, original get receives None`` (m: int) =
      let set (p: string voption) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone @>



  module voption_noSetModel =


    [<Property>]
    let ``when original get returns ValueSome, final get returns the inner value`` (x: int) =
      let get = string >> ValueSome
      let d = Binding.twoWayOpt(get, (fail: _ voption -> int)) |> getTwoWayData

      test <@ d.Get x |> unbox = (get x).Value @>


    [<Property>]
    let ``when original get returns ValueNone, final get returns null`` (x: int) =
      let get _ = ValueNone
      let d = Binding.twoWayOpt(get, (fail: _ voption -> int)) |> getTwoWayData

      test <@ isNull (d.Get x) @>


    [<Property>]
    let ``when final set receives a non-null value, original get receives ValueSome`` (m: int) (p: string) =
      let set (p: string voption) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) @>


    [<Property>]
    let ``when final set receives null, original get receives ValueNone`` (m: int) =
      let set (p: string voption) = p |> ValueOption.map ((+) (string m))
      let d = Binding.twoWayOpt((fun _ -> ValueSome ""), set) |> getTwoWayData

      test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone @>



module twoWayValidate =


  module setModel_validateVoption =


    //[<Fact>]
    //let ``final get returns value from original get`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string<int>
    //    let d = Binding.twoWayValidate(get, fail2, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Get x |> unbox = get x @>
    //  }


    //[<Fact>]
    //let ``final set returns value from original set`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string) (m: int) = p + string m
    //    let d = Binding.twoWayValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set p m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayValidate(fail, fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module setModel_validateOption =


    //[<Fact>]
    //let ``final get returns value from original get`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string<int>
    //    let d = Binding.twoWayValidate(get, fail2, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Get x |> unbox = get x @>
    //  }


    //[<Fact>]
    //let ``final set returns value from original set`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string) (m: int) = p + string m
    //    let d = Binding.twoWayValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set p m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayValidate(fail, fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module setModel_validateResult =


    //[<Fact>]
    //let ``final get returns value from original get`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string<int>
    //    let d = Binding.twoWayValidate(get, fail2, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Get x |> unbox = get x @>
    //  }


    //[<Fact>]
    //let ``final set returns value from original set`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string) (m: int) = p + string m
    //    let d = Binding.twoWayValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set p m @>
    //  }

    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [] else [ err ]
      let d = Binding.twoWayValidate(fail, fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module noSetModel_validateVoption =


    //[<Fact>]
    //let ``final get returns value from original get`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string<int>
    //    let d = Binding.twoWayValidate(get, (fail: string -> int), (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Get x |> unbox = get x @>
    //  }


    //[<Fact>]
    //let ``final set returns value from original set`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string) = p + p
    //    let d = Binding.twoWayValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set p @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayValidate(fail, (fail: string -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module noSetModel_validateOption =


    //[<Fact>]
    //let ``final get returns value from original get`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string<int>
    //    let d = Binding.twoWayValidate(get, (fail: string -> int), (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Get x |> unbox = get x @>
    //  }


    //[<Fact>]
    //let ``final set returns value from original set`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string) = p + p
    //    let d = Binding.twoWayValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set p @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayValidate(fail, (fail: string -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module noSetModel_validateResult =


    //[<Fact>]
    //let ``final get returns value from original get`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string<int>
    //    let d = Binding.twoWayValidate(get, (fail: string -> int), (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Get x |> unbox = get x @>
    //  }


    //[<Fact>]
    //let ``final set returns value from original set`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string) = p + p
    //    let d = Binding.twoWayValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set p @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [] else [ err ]
      let d = Binding.twoWayValidate(fail, (fail: string -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



module twoWayOptValidate =


  module voption_setModel_validateVoption =


    //[<Fact>]
    //let ``when original get returns ValueSome, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> ValueSome
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns ValueNone, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives ValueSome`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) m @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives ValueNone`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ voption), fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module voption_setModel_validateOption =


    //[<Fact>]
    //let ``when original get returns ValueSome, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> ValueSome
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns ValueNone, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ option)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives ValueSome`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) m @>
    //  }

    //[<Fact>]
    //let ``when final set receives null, original get receives ValueNone`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ voption), fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module voption_setModel_validateResult =


    //[<Fact>]
    //let ``when original get returns ValueSome, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> ValueSome
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns ValueNone, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives ValueSome`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) m @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives ValueNone`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string voption) (m: int) = p |> ValueOption.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone m @>
    //  }

    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [] else [ err ]
      let d = Binding.twoWayOptValidate((fail: _ -> _ voption), fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module option_setModel_validateVoption =


    //[<Fact>]
    //let ``when original get returns Some, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> Some
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns None, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives Some`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string option) (m: int) = p |> Option.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (Some p) m @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives None`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string option) (m: int) = p |> Option.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set None m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ option), fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module option_setModel_validateOption =


    //[<Fact>]
    //let ``when original get returns Some, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> Some
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns None, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> _ option)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives Some`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string option) (m: int) = p |> Option.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (Some p) m @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives None`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string option) (m: int) = p |> Option.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set None m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ option), fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module option_setModel_validateResult =


    //[<Fact>]
    //let ``when original get returns Some, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> Some
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns None, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, fail2, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives Some`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string option) (m: int) = p |> Option.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (Some p) m @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives None`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string option) (m: int) = p |> Option.map ((+) (string m))
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set None m @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [] else [ err ]
      let d = Binding.twoWayOptValidate((fail: _ -> _ option), fail2, validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module voption_noSetModel_validateVoption =


    //[<Fact>]
    //let ``when original get returns ValueSome, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> ValueSome
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ voption)) |> getValidationData

    //[<Fact>]
    //let ``when original get returns ValueNone, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ voption)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives ValueSome`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) @>
    //  }

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //[<Fact>]
    //let ``when final set receives null, original get receives ValueNone`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ voption), (fail: _ -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module voption_noSetModel_validateOption =


    //[<Fact>]
    //let ``when original get returns ValueSome, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> ValueSome
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ option)) |> getValidationData

    //[<Fact>]
    //let ``when original get returns ValueNone, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ option)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives ValueSome`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) @>
    //  }

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //[<Fact>]
    //let ``when final set receives null, original get receives ValueNone`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ voption), (fail: _ -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module voption_noSetModel_validateResult =


    //[<Fact>]
    //let ``when original get returns ValueSome, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> ValueSome
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> Result<_,_>)) |> getValidationData

    //[<Fact>]
    //let ``when original get returns ValueNone, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = ValueNone
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives ValueSome`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (ValueSome p) @>
    //  }

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //[<Fact>]
    //let ``when final set receives null, original get receives ValueNone`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string voption) = p |> ValueOption.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set ValueNone @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [] else [ err ]
      let d = Binding.twoWayOptValidate((fail: _ -> _ voption), (fail: _ -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module option_noSetModel_validateVoption =


    //[<Fact>]
    //let ``when original get returns Some, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> Some
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ voption)) |> getValidationData

    //[<Fact>]
    //let ``when original get returns None, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ voption)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives Some`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string option) = p |> Option.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (Some p) @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives None`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string option) = p |> Option.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ voption)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set None @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ option), (fail: _ -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module option_noSetModel_validateOption =


    //[<Fact>]
    //let ``when original get returns Some, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> Some
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns None, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> _ option)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives Some`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string option) = p |> Option.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (Some p) @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives None`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string option) = p |> Option.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> _ option)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set None @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [ err ] else []
      let d = Binding.twoWayOptValidate((fail: _ -> _ option), (fail: _ -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



  module option_noSetModel_validateResult =


    //[<Fact>]
    //let ``when original get returns Some, final get returns the inner value`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get = string >> Some
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Get x |> unbox = (get x).Value @>
    //  }


    //[<Fact>]
    //let ``when original get returns None, final get returns null`` () =
    //  Property.check <| property {
    //    let! x = GenX.auto<int>

    //    let get _ = None
    //    let d = Binding.twoWayOptValidate(get, (fail: _ -> int), (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ isNull (d.Get x) @>
    //  }


    //[<Fact>]
    //let ``when final set receives a non-null value, original get receives Some`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>
    //    let! p = GenX.auto<string>

    //    let set (p: string option) = p |> Option.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set (p :> objnull) m |> unbox = set (Some p) @>
    //  }


    //[<Fact>]
    //let ``when final set receives null, original get receives None`` () =
    //  Property.check <| property {
    //    let! m = GenX.auto<int>

    //    let set (p: string option) = p |> Option.map (fun x -> x + x)
    //    let d = Binding.twoWayOptValidate(fail, set, (fail: _ -> Result<_,_>)) |> getValidationData

    //    test <@ d.Set Unchecked.defaultof<_> m |> unbox = set None @>
    //  }


    [<Property>]
    let ``final validate returns value from original validate`` (x: int) (err: string) =
      let validate x = if x < 0 then [] else [ err ]
      let d = Binding.twoWayOptValidate((fail: _ -> _ option), (fail: _ -> int), validate) |> getValidationData

      test <@ d.Validate x |> unbox = validate x @>



module cmd =


  module model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmd(fail)
      test <@ binding.Name = bindingName @>



  module noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmd(obj())
      test <@ binding.Name = bindingName @>



module cmdIf =


  module explicitCanExec_model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdIf(fail, fail)
      test <@ binding.Name = bindingName @>


  module explicitCanExec_noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdIf(obj(), fail)
      test <@ binding.Name = bindingName @>



  module voption =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdIf(fail: _ -> _ voption)
      test <@ binding.Name = bindingName @>



  module option =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdIf(fail: _ -> _ option)
      test <@ binding.Name = bindingName @>



  module result =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdIf(fail: _ -> Result<_,_>)
      test <@ binding.Name = bindingName @>



module cmdParam =


  module model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParam(fail2)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec wrapped in ValueSome`` (m: int) (p: string) =
      let exec (p: objnull) (m: int) = unbox p + string m
      let d = Binding.cmdParam(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p m |> ValueSome) @>


    [<Property>]
    let ``canExec always returns true`` (m: int) (p: string) =
      let d = Binding.cmdParam(fail2) |> getCmdData
      test <@ d.CanExec (p :> objnull) m = true @>



  module noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParam(fail: objnull -> obj)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns original value wrapped in ValueSome`` (m: int) (p: string) =
      let exec (p: objnull) = string p
      let d = Binding.cmdParam(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p |> ValueSome) @>


    [<Property>]
    let ``canExec always returns true`` (m: int) (p: string) =
      let d = Binding.cmdParam(fail: objnull -> obj) |> getCmdData
      test <@ d.CanExec (p :> objnull) m = true @>



module cmdParamIf =


  module explicitCanExec_model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail, fail)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec wrapped in ValueSome`` (m: int) (p: string) =
      let exec (p: objnull) (m: int) = unbox p + string m
      let d = Binding.cmdParamIf(exec, fail) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p m |> ValueSome) @>


    [<Property>]
    let ``final canExec returns value from original canExec`` (m: int) (p: string) =
      let canExec (p: objnull) m = (unbox<string> p).Length + m > 0
      let d = Binding.cmdParamIf(fail, canExec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = canExec p m @>



  module voption_model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail2: _ -> _ -> _ voption)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec`` (m: int) (p: string) =
      let exec (p: objnull) m = (p |> nonNull :?> string).Length + m |> ValueSome |> ValueOption.filter (fun x -> x > 0)
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = exec p m @>


    [<Property>]
    let ``final canExec returns true if original exec returns ValueSome`` (m: int) (p: string) =
      let exec (p: objnull) m = (p |> nonNull :?> string).Length + m |> ValueSome
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = true @>


    [<Property>]
    let ``final canExec returns false if original exec returns ValueNone`` (m: int) (p: string) =
      let exec (_: objnull) _ = ValueNone
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = false @>



  module option_model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail2: _ -> _ -> _ option)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec converted to ValueOption`` (m: int) (p: string) =
      let exec (p: objnull) m = (p |> nonNull :?> string).Length + m |> Some |> Option.filter (fun x -> x > 0)
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p m |> ValueOption.ofOption) @>


    [<Property>]
    let ``final canExec returns true if original exec returns Some`` (m: int) (p: string) =
      let exec (p: objnull) m = (p |> nonNull :?> string).Length + m |> Some
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = true @>


    [<Property>]
    let ``final canExec returns false if original exec returns None`` (m: int) (p: string) =
      let exec (_: objnull) _ = None
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = false @>



  module result_model =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail2: _ -> _ -> Result<_,_>)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns Ok value from original exec converted to ValueOption`` (m: int) (p: string) =
      let exec (p: objnull) m =
        let x = (p |> nonNull :?> string).Length + m
        if x > 0 then Ok x else Error (string x)
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p m |> ValueOption.ofOk) @>


    [<Property>]
    let ``final canExec returns true if original exec returns Ok`` (m: int) (p: string) =
      let exec (p: objnull) m = (p |> nonNull :?> string).Length + m |> Ok
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = true @>


    [<Property>]
    let ``final canExec returns false if original exec returns Error`` (m: int) (p: string) (err: byte) =
      let exec (_: objnull) _ = Error err
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = false @>



  module explicitCanExec_noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf((fail: objnull -> obj), fail)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec wrapped in ValueSome`` (m: int) (p: string) =
      let exec (p: objnull) = (unbox<string> p).Length
      let d = Binding.cmdParamIf(exec, fail) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p |> ValueSome) @>


    [<Property>]
    let ``final canExec returns value from original canExec`` (m: int) (p: string) =
      let canExec (p: objnull) = (unbox<string> p).Length + m > 0
      let d = Binding.cmdParamIf(fail, canExec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = canExec p @>



  module voption_noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail: _ -> _ voption)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec`` (m: int) (p: string) =
      let exec (p: objnull) = (p |> nonNull :?> string).Length |> ValueSome |> ValueOption.filter (fun x -> x > 0)
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = exec p @>


    [<Property>]
    let ``final canExec returns true if original exec returns ValueSome`` (m: int) (p: string) =
      let exec (p: objnull) = (p |> nonNull :?> string).Length |> ValueSome
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = true @>


    [<Property>]
    let ``final canExec returns false if original exec returns ValueNone`` (m: int) (p: string) =
      let exec (_: objnull) = ValueNone
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = false @>





  module option_noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail: _ -> _ option)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns value from original exec converted to ValueOption`` (m: int) (p: string) =
      let exec (p: objnull) = (p |> nonNull :?> string).Length |> Some |> Option.filter (fun x -> x > 0)
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p |> ValueOption.ofOption) @>


    [<Property>]
    let ``final canExec returns true if original exec returns Some`` (m: int) (p: string) =
      let exec (p: objnull) = (p |> nonNull :?> string).Length |> Some
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = true @>


    [<Property>]
    let ``final canExec returns false if original exec returns None`` (m: int) (p: string) =
      let exec (_: objnull) = None
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = false @>



  module result_noModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.cmdParamIf(fail: _ -> Result<_,_>)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final exec returns Ok value from original exec converted to ValueOption`` (m: int) (p: string) =
      let exec (p: objnull) =
        let x = (p |> nonNull :?> string).Length
        if x > 0 then Ok x else Error (string x)
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.Exec (p :> objnull) m = (exec p |> ValueOption.ofOk) @>


    [<Property>]
    let ``final canExec returns true if original exec returns Ok`` (m: int) (p: string) =
      let exec (p: objnull) = (p |> nonNull :?> string).Length |> Ok
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = true @>


    [<Property>]
    let ``final canExec returns false if original exec returns Error`` (m: int) (p: string) (err: byte) =
      let exec (_: objnull) = Error err
      let d = Binding.cmdParamIf(exec) |> getCmdData

      test <@ d.CanExec (p :> objnull) m = false @>



module subModel =


  module noToMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModel(fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel combines main model and return value of getSubModel, and wraps in ValueSome`` (x: int) =
      let getSubModel = string<int>
      let d = Binding.subModel(getSubModel, []) |> getSubModelData
      test <@ d.GetModel x = ((x, getSubModel x) |> box |> ValueSome) @>


    [<Property>]
    let ``final toMsg simply unboxes`` (m: int) (x: int) =
      let d = Binding.subModel((fun _ -> 0), []) |> getSubModelData
      test <@ d.ToMsg m (box x) = x @>

  module toMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModel(fail, fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel combines main model and return value of getSubModel, and wraps in ValueSome`` (x: int) =
      let getSubModel = string<int>
      let d = Binding.subModel(getSubModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ((x, getSubModel x) |> box |> ValueSome) @>


    [<Property>]
    let ``final toMsg returns value from original toMsg`` (m: int) (x: int) =
      let toMsg = string<int>
      let d = Binding.subModel((fun _ -> 0), toMsg, []) |> getSubModelData

      test <@ d.ToMsg m (box x) = toMsg x @>


  module toMsg_toBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModel(fail, fail, fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel calls toBindingModel on main model and return value of getSubModel, and wraps in ValueSome`` (x: int) =
      let getSubModel = string<int>
      let toBindingModel (m: int, s: string) = m + s.Length
      let d = Binding.subModel(getSubModel, toBindingModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ((x, getSubModel x) |> toBindingModel |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final toMsg returns value from original toMsg`` (m: int) (x: int) =
      let toMsg = string<int>
      let d = Binding.subModel((fun _ -> 0), (fun _ -> 0), toMsg, []) |> getSubModelData

      test <@ d.ToMsg m (box x) = toMsg x @>



module subModelOpt =


  module voption_noToMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelOpt((fail: _ -> _ voption), [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel combines main model and inner return value of getSubModel if ValueSome`` (x: int) =
      let getSubModel = string >> ValueSome
      let d = Binding.subModelOpt(getSubModel, []) |> getSubModelData
      test <@ d.GetModel x = ((x, (getSubModel x).Value) |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final getModel returns ValueNone if getSubModel returns ValueNone`` (x: int) =
      let getSubModel (_: int) : string voption = ValueNone
      let d = Binding.subModelOpt(getSubModel, []) |> getSubModelData
      test <@ d.GetModel x = ValueNone @>


    [<Property>]
    let ``final toMsg simply unboxes`` (m: int) (x: int) =
      let d = Binding.subModelOpt((fun _ -> ValueSome 0), []) |> getSubModelData
      test <@ d.ToMsg m (box x) = x @>



  module option_noToMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelOpt((fail: _ -> _ option), [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel combines main model and inner return value of getSubModel if ValueSome`` (x: int) =
      let getSubModel = string >> Some
      let d = Binding.subModelOpt(getSubModel, []) |> getSubModelData
      test <@ d.GetModel x = ((x, (getSubModel x).Value) |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final getModel returns ValueNone if getSubModel returns ValueNone`` (x: int) =
      let getSubModel (_: int) : string option = None
      let d = Binding.subModelOpt(getSubModel, []) |> getSubModelData
      test <@ d.GetModel x = ValueNone @>


    [<Property>]
    let ``final toMsg simply unboxes`` (m: int) (x: int) =
      let d = Binding.subModelOpt((fun _ -> Some 0), []) |> getSubModelData
      test <@ d.ToMsg m (box x) = x @>


  module voption_toMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelOpt((fail: _ -> _ voption), fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel combines main model and inner return value of getSubModel if ValueSome`` (x: int) =
      let getSubModel = string >> ValueSome
      let d = Binding.subModelOpt(getSubModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ((x, (getSubModel x).Value) |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final getModel returns ValueNone if getSubModel returns ValueNone`` (x: int) =
      let getSubModel (_: int) : string voption = ValueNone
      let d = Binding.subModelOpt(getSubModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ValueNone @>


    [<Property>]
    let ``final toMsg returns value from original toMsg`` (m: int) (x: int) =
      let toMsg = string<int>
      let d = Binding.subModelOpt((fun _ -> ValueSome 0), toMsg, []) |> getSubModelData

      test <@ d.ToMsg m (box x) = toMsg x @>



  module option_toMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelOpt((fail: _ -> _ option), fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel combines main model and inner return value of getSubModel if ValueSome`` (x: int) =
      let getSubModel = string >> Some
      let d = Binding.subModelOpt(getSubModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ((x, (getSubModel x).Value) |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final getModel returns ValueNone if getSubModel returns ValueNone`` (x: int) =
      let getSubModel (_: int) : string option = None
      let d = Binding.subModelOpt(getSubModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ValueNone @>


    [<Property>]
    let ``final toMsg returns value from original toMsg`` (m: int) (x: int) =
      let toMsg = string<int>
      let d = Binding.subModelOpt((fun _ -> Some 0), toMsg, []) |> getSubModelData

      test <@ d.ToMsg m (box x) = toMsg x @>


  module voption_toMsg_toBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelOpt((fail: _ -> _ voption), fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel calls toBindingModel on main model and inner return value of getSubModel if ValueSome`` (x: int) =
      let getSubModel = string >> ValueSome
      let toBindingModel (m: int, s: string) = m + s.Length
      let d = Binding.subModelOpt(getSubModel, toBindingModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ((x, (getSubModel x).Value) |> toBindingModel |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final getModel returns ValueNone if getSubModel returns ValueNone`` (x: int) =
      let getSubModel (_: int) : string voption = ValueNone
      let d = Binding.subModelOpt(getSubModel, fail, fail, []) |> getSubModelData
      test <@ d.GetModel x = ValueNone @>


    [<Property>]
    let ``final toMsg returns value from original toMsg`` (m: int) (x: int) =
      let toMsg = string<int>
      let d = Binding.subModelOpt((fun _ -> ValueSome 0), (fun _ -> ValueSome 0), toMsg, []) |> getSubModelData

      test <@ d.ToMsg m (box x) = toMsg x @>



  module option_toMsg_toBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelOpt((fail: _ -> _ option), fail, fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModel calls toBindingModel on main model and inner return value of getSubModel if Some`` (x: int) =
      let getSubModel = string >> Some
      let toBindingModel (m: int, s: string) = m + s.Length
      let d = Binding.subModelOpt(getSubModel, toBindingModel, fail, []) |> getSubModelData
      test <@ d.GetModel x = ((x, (getSubModel x).Value) |> toBindingModel |> box |> nonNull |> ValueSome) @>


    [<Property>]
    let ``final getModel returns ValueNone if getSubModel returns ValueNone`` (x: int) =
      let getSubModel (_: int) : string option = None
      let d = Binding.subModelOpt(getSubModel, fail, fail, []) |> getSubModelData
      test <@ d.GetModel x = ValueNone @>


    [<Property>]
    let ``final toMsg returns value from original toMsg`` (m: int) (x: int) =
      let toMsg = string<int>
      let d = Binding.subModelOpt((fun _ -> Some 0), (fun _ _ -> Some 0), toMsg, []) |> getSubModelData

      test <@ d.ToMsg m (box x) = toMsg x @>



module subModelSeqKeyed =


  module noToMsg_noToBindingModel =

    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelSeq(fail, fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModels returns tuples of the items returned by getSubModels and the main model`` (m: string) =
      let getSubModels : string -> char list = Seq.toList
      let d = Binding.subModelSeq(getSubModels, fail, []) |> getSubModelSeqKeyedData
      test <@ d.GetSubModels m |> Seq.map unbox |> Seq.toList = (m |> getSubModels |> List.map (fun s -> m, s)) @>


    [<Property>]
    let ``final getId returns the ID of each element in final getModels`` (m: string) =
      let getSubModels : string -> char list = Seq.toList
      let getId : char -> string = string
      let d = Binding.subModelSeq(getSubModels, getId, []) |> getSubModelSeqKeyedData
      test <@ d.GetSubModels m |> Seq.map d.BmToId |> Seq.map unbox |> Seq.toList = (m |> getSubModels |> List.map getId) @>


  module toMsg_noToBindingModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelSeq(fail, fail, fail, [])
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``final getModels returns tuples of the items returned by getSubModels and the main model`` (m: string) =
      let getSubModels : string -> char list = Seq.toList
      let d = Binding.subModelSeq(getSubModels, fail, fail, []) |> getSubModelSeqKeyedData
      test <@ d.GetSubModels m |> Seq.map unbox |> Seq.toList = (m |> getSubModels |> List.map (fun s -> m, s)) @>


    [<Property>]
    let ``final getId returns the ID of each element in final getModels`` (m: string) =
      let getSubModels : string -> char list = Seq.toList
      let getId : char -> string = string
      let d = Binding.subModelSeq(getSubModels, getId, fail, []) |> getSubModelSeqKeyedData
      test <@ d.GetSubModels m |> Seq.map d.BmToId |> Seq.map unbox |> Seq.toList = (m |> getSubModels |> List.map getId) @>


  module toMsg_toBindingModel =


      [<Property>]
      let ``sets the correct binding name`` (bindingName: string) =
        let binding = bindingName |> Binding.subModelSeq(fail, fail, fail, fail, bindings = [])
        test <@ binding.Name = bindingName @>


      [<Property>]
      let ``final getModels returns output of toBindingModel called with tuples of the items returned by getSubModels and the main model``
          (m: string) =
        let getSubModels : string -> char list = Seq.toList
        let toBindingModel (m: string, c: char) = (m + string c).Length
        let d = Binding.subModelSeq(getSubModels, toBindingModel, fail, fail, []) |> getSubModelSeqKeyedData
        test <@ d.GetSubModels m |> Seq.map unbox |> Seq.toList = (m |> getSubModels |> List.map (fun s -> toBindingModel (m, s))) @>


      [<Property>]
      let ``final getId returns the ID of each element in final getModels`` (m: string) =
        let getSubModels : string -> char list = Seq.toList
        let toBindingModel (m: string, c: char) = (m + string c).Length
        let getId i = i * 2
        let d = Binding.subModelSeq(getSubModels, toBindingModel, getId, fail, []) |> getSubModelSeqKeyedData
        test <@ d.GetSubModels m |> Seq.map d.BmToId |> Seq.map unbox |> Seq.toList = (m |> getSubModels |> List.map (fun s -> toBindingModel (m, s)) |> List.map getId) @>



module subModelSelectedItem =


  module voption_setModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelSelectedItem("", (fail: _ -> _ voption), fail2)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``sets the correct subModelSeqBindingName`` (name: string) =
      let d = Binding.subModelSelectedItem(name, (fail: _ -> _ voption), fail2) |> getSubModelSelectedItemData
      test <@ d.SubModelSeqBindingName = name @>


    [<Property>]
    let ``final get returns value from original get`` (x: int) (useNone: bool) =
      let get (x: int) = if useNone then ValueNone else x |> string |> ValueSome
      let d = Binding.subModelSelectedItem("", get, fail2) |> getSubModelSelectedItemData
      test <@ d.Get x |> ValueOption.map unbox<string> = get x @>


    [<Property>]
    let ``final set returns value from original set`` (m: int) (p: string voption) =
      let get _ = ValueNone
      let set (p: string voption) m = p |> ValueOption.map (fun p -> p.Length + m |> string)
      let d = Binding.subModelSelectedItem("", get, set) |> getSubModelSelectedItemData
      test <@ d.Set (p |> ValueOption.map (box >> nonNull)) m = set p m @>


  module option_setModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelSelectedItem("", (fail: _ -> _ option), fail2)
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``sets the correct subModelSeqBindingName`` (name: string) =
      let d = Binding.subModelSelectedItem(name, (fail: _ -> _ option), fail2) |> getSubModelSelectedItemData
      test <@ d.SubModelSeqBindingName = name @>


    [<Property>]
    let ``final get returns value from original get converted to ValueOption`` (x: int) (useNone: bool) =
      let get (x: int) = if useNone then None else x |> string |> Some
      let d = Binding.subModelSelectedItem("", get, fail2) |> getSubModelSelectedItemData
      test <@ d.Get x |> ValueOption.map unbox = (get x |> ValueOption.ofOption) @>


    [<Property>]
    let ``final set returns value from original set`` (m: int) (p: string option) =
      let get _ = None
      let set (p: string option) m = p |> ValueOption.ofOption |> ValueOption.map (fun p -> p.Length + m |> string)
      let d = Binding.subModelSelectedItem("", get, set) |> getSubModelSelectedItemData
      test <@ d.Set (p |> ValueOption.ofOption |> ValueOption.map (box >> nonNull)) m = set p m @>


  module voption_noSetModel =


      [<Property>]
      let ``sets the correct binding name`` (bindingName: string) =
        let binding = bindingName |> Binding.subModelSelectedItem("", (fail: _ -> _ voption), (fail: _ -> obj))
        test <@ binding.Name = bindingName @>


      [<Property>]
      let ``sets the correct subModelSeqBindingName`` (name: string) =
        let d = Binding.subModelSelectedItem(name, (fail: _ -> _ voption), (fail: _ -> obj)) |> getSubModelSelectedItemData
        test <@ d.SubModelSeqBindingName = name @>


      [<Property>]
      let ``final get returns value from original get`` (x: int) (useNone: bool) =
        let get (x: int) = if useNone then ValueNone else x |> string |> ValueSome
        let d = Binding.subModelSelectedItem("", get, (fail: _ -> obj)) |> getSubModelSelectedItemData
        test <@ d.Get x |> ValueOption.map unbox = get x @>


      [<Property>]
      let ``final set returns value from original set`` (m: int) (p: string voption) =
        let get _ = ValueNone
        let set (p: string voption) = p |> ValueOption.map (fun p -> p.Length |> string)
        let d = Binding.subModelSelectedItem("", get, set) |> getSubModelSelectedItemData
        test <@ d.Set (p |> ValueOption.map (box >> nonNull)) m = set p @>


  module option_noSetModel =


    [<Property>]
    let ``sets the correct binding name`` (bindingName: string) =
      let binding = bindingName |> Binding.subModelSelectedItem("", (fail: _ -> _ option), (fail: _ -> obj))
      test <@ binding.Name = bindingName @>


    [<Property>]
    let ``sets the correct subModelSeqBindingName`` (name: string) =
      let d = Binding.subModelSelectedItem(name, (fail: _ -> _ option), (fail: _ -> obj)) |> getSubModelSelectedItemData
      test <@ d.SubModelSeqBindingName = name @>


    [<Property>]
    let ``final get returns value from original get converted to ValueOption`` (x: int) (useNone: bool) =
      let get (x: int) = if useNone then None else x |> string |> Some
      let d = Binding.subModelSelectedItem("", get, (fail: _ -> obj)) |> getSubModelSelectedItemData
      test <@ d.Get x |> ValueOption.map unbox = (get x |> ValueOption.ofOption) @>


    [<Property>]
    let ``final set returns value from original set`` (m: int) (p: string option) =
      let get _ = None
      let set (p: string option) = p  |> ValueOption.ofOption |> ValueOption.map (fun p -> p.Length |> string)
      let d = Binding.subModelSelectedItem("", get, set) |> getSubModelSelectedItemData
      test <@ d.Set (p |> ValueOption.ofOption |> ValueOption.map (box >> nonNull)) m = set p @>



module sorting =

  open BindingVmHelpers

  [<Property>]
  let ``SubModelSelectedItemData sorted last`` (s: string) =
    let data =
      [ SubModelSelectedItemData { Get = fail; Set = fail2; SubModelSeqBindingName = s }
        SubModelSeqKeyedData { GetSubModels = fail; BmToId = fail; CreateViewModel = fail; CreateCollection = fail; UpdateViewModel = fail; ToMsg = fail; VmToId = fail }
        SubModelSelectedItemData { Get = fail; Set = fail2; SubModelSeqBindingName = s }
      ] |> List.map BaseBindingData
    let sorted = data |> List.sortWith (SubModelSelectedItemLast().CompareBindingDatas())
    match sorted with
    | [_; BaseBindingData (SubModelSelectedItemData _); BaseBindingData (SubModelSelectedItemData _)] -> ()
    | _ -> failwith "SubModelSelectedItemData was not sorted last"
