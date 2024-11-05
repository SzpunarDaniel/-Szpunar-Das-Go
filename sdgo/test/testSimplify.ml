open QCheck
open Sdgo.State

let testSimplify = 
  Test.make
    ~name:"tests if State.simplify works correctly with random values"
    (QCheck.int_range 2 1000)
    (fun x ->
      let list = List.init x (fun _ -> x) in
        List.length (State.simplify list) = 1
    )


let () =
  QCheck_runner.run_tests_main [testSimplify]