(* if you use this function to compare two strings (returns true if the same
   string), then you avoid several of the functions in problem 1 having
   polymorphic types that may be confusing *)
fun same_string(s1 : string, s2 : string) =
    s1 = s2

fun all_except_option (x : string, y : string list) =
    case y of
        [] => NONE
      | y'::ys =>
            if same_string(x, y') 
            then SOME ys
            else case all_except_option (x, ys) of
                     NONE => NONE
                   | SOME rest => SOME (y'::rest)

    
fun get_substitutions1 (x : string list list, y : string) =

    case x of 
        [] => []
      | x'::xs => case all_except_option (y, x') of
                    NONE => []
                   | SOME rest => get_substitutions1 (xs, y) @ rest


fun get_substitutions2 (x : string list list, y : string) =

    let
    fun get_substitutions (x : string list list, y : string, acc : string list) =
    case x of 
        [] => acc
      | x'::xs => case all_except_option (y, x') of
                    NONE => get_substitutions (xs, y, acc)
                   | SOME rest => get_substitutions (xs, y, acc @ rest)
    in
    get_substitutions (x , y, [])
    end

type name = {first:string, middle:string, last:string}

fun similar_names (str_lst : string list list, {first = x, middle = y, last = z} : name) =

    let
        val names = x :: get_substitutions2 (str_lst, x)
        fun produce_name str = 
            case str of 
                [] => []
              | str'::str_tl => {first = str', middle = y, last = z}:: produce_name (str_tl)
    in
        produce_name (names)
    end




(* you may assume that Num is always used with values 2, 3, ..., 10
   though it will not really come up *)
datatype suit = Clubs | Diamonds | Hearts | Spades
datatype rank = Jack | Queen | King | Ace | Num of int 
type card = suit * rank

datatype color = Red | Black
datatype move = Discard of card | Draw 

exception IllegalMove


fun card_color ((card_suit, card_rank) : card) =

    case card_suit of
        Spades =>Black
      | Clubs  =>Black
      | _ => Red


fun card_value ((card_suit, card_rank) : card) =

    case card_rank of
        Ace => 11
      | Num i => i
      | _   => 10


fun remove_card (cs : card list, c : card, e : exn) =

    case cs of
        [] => raise e 
       | x::xs => if x = c 
                  then xs
                  else x::remove_card (xs, c, e)



fun all_same_color cs =

    case cs of 
        _::[] => true
      | x::(y::xs) => if card_color x = card_color y  
                      then all_same_color (y::xs)
                      else false



fun sum_cards cs =

    let 
        fun sum_cards_tail (cs : card list, acc : int) =

            case cs of
                [] => acc
              | x::xs => sum_cards_tail (xs, acc + card_value x)
    in
        sum_cards_tail (cs, 0)
    end


fun score (cs : card list, goal : int) =

    let
        val preliminary_score = sum_cards cs 
    in
        if preliminary_score > goal
        then if all_same_color cs
             then ((preliminary_score-goal)*3) div 2
             else (preliminary_score-goal)*3
        else if all_same_color cs
             then (goal-preliminary_score) div 2
             else (goal-preliminary_score)
    end



fun officiate (cs : card list, move : move list, goal : int) =

   let  
        fun card_run (hs : card list, cs : card list, move : move list) =
            case move of 
              y::ys => 
                (case y of
                    Draw => (case cs of
                              x::xs => if score (x::hs, goal) > goal
                                       then score (x::hs, goal)
                                       else card_run (x::hs, xs, ys)
                             | [] => score (hs, goal)  
                        )
                  | Discard i => card_run (remove_card (hs, i, IllegalMove), cs, ys)
                )
            | [] => score (hs, goal) 
    in
        card_run ([], cs, move) 
    end

