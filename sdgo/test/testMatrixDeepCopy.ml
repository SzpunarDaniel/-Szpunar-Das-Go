open QCheck
open Sdgo.State
let testMatrixDeepCopy =
  Test.make
    ~name:"tests if State.matrixDeepCopy works correctly with random values"
    (QCheck.int_range 1 1000)
    (fun x -> 
      let originalArray = Array.make_matrix x x x in
        let copiedArray = State.matrixDeepCopy originalArray in
          (originalArray = copiedArray && originalArray != copiedArray)
          (* originalArray = copiedArray should return true because both arrays should contain the same elements
             originalArray != copiedArray should return true because both arrays should have different references  *)
    )

let () =
  QCheck_runner.run_tests_main [testMatrixDeepCopy]