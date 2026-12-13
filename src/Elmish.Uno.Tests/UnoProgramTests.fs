module Elmish.Uno.Tests.UnoProgramTests

open Xunit
open Swensen.Unquote

open Elmish
open Elmish.Uno


type Msg =
  | Increment
  | Original
  | Added


[<AutoOpen>]
module Helpers =


  let init (count: int) = count, Cmd.ofMsg Original


  let update msg count =
    match msg with
    | Increment -> count + 1, Cmd.ofMsg Original
    | Original
    | Added -> count, Cmd.none


  let program = UnoProgram.mkProgram init update []


  /// Adds a command after the command that came with the model.
  let addCommand (model: int, cmd) = model, Cmd.batch [ cmd; Cmd.ofMsg Added ]


  /// The messages that the effects of the command dispatch, in the order of the effects.
  let dispatchedBy (cmd: Cmd<Msg>) =
    let dispatched = ResizeArray()
    cmd |> List.iter (fun effect -> effect dispatched.Add)
    dispatched



module mapInit =


  [<Fact>]
  let ``must replace the init function with the mapped one`` () =
    let mapped = program |> UnoProgram.mapInit (fun init arg -> init (arg * 2) |> addCommand)

    let count, cmd = Program.init mapped.ElmishProgram 3

    test <@ count = 6 @>
    Assert.Equal<Msg>([ Original; Added ], dispatchedBy cmd)


  [<Fact>]
  let ``must leave the update function as it is`` () =
    let mapped = program |> UnoProgram.mapInit (fun init arg -> init arg |> addCommand)

    let count, cmd = Program.update mapped.ElmishProgram Increment 3

    test <@ count = 4 @>
    Assert.Equal<Msg>([ Original ], dispatchedBy cmd)



module mapUpdate =


  [<Fact>]
  let ``must replace the update function with the mapped one`` () =
    let mapped = program |> UnoProgram.mapUpdate (fun update msg count -> update msg (count * 2) |> addCommand)

    let count, cmd = Program.update mapped.ElmishProgram Increment 3

    test <@ count = 7 @>
    Assert.Equal<Msg>([ Original; Added ], dispatchedBy cmd)


  [<Fact>]
  let ``must leave the init function as it is`` () =
    let mapped = program |> UnoProgram.mapUpdate (fun update msg count -> update msg count |> addCommand)

    let count, cmd = Program.init mapped.ElmishProgram 3

    test <@ count = 3 @>
    Assert.Equal<Msg>([ Original ], dispatchedBy cmd)
