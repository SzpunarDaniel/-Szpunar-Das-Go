
module Input_receiver : 
sig
  val tuple_of_coordinates : string -> int -> (int*int)
  val askBoardSize : unit -> int
  val askCoordinates : int -> (int*int)
  val askDeadStones : int -> (int*int)
end