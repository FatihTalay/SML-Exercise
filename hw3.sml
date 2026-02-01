exception NoAnswer

datatype pattern = Wildcard
		 | Variable of string
		 | UnitP
		 | ConstP of int
		 | TupleP of pattern list
		 | ConstructorP of string * pattern

datatype valu = Const of int
	      | Unit
	      | Tuple of valu list
	      | Constructor of string * valu

fun g f1 f2 p =
    let 
	val r = g f1 f2 
    in
	case p of
	    Wildcard          => f1 ()
	  | Variable x        => f2 x
	  | TupleP ps         => List.foldl (fn (p,i) => (r p) + i) 0 ps
	  | ConstructorP(_,p) => r p
	  | _                 => 0
    end

fun only_capitals s =
    List.filter (fn x => Char.isUpper (String.sub (x, 0))) s


fun longest_string1 s =

    foldl (fn (x, y) => if String.size x > String.size y then x else y) "" s


fun longest_string2 s =

    foldl (fn (x, y) => if String.size y > String.size x then y else x) "" s


fun longest_string_helper function s =

    foldl (fn (x, y) => if function ((String.size x), (String.size y)) then x else y) "" s


val longest_string3 = longest_string_helper (fn (x, y) =>  x > y)

val longest_string4 = longest_string_helper (fn (x, y) => not (y > x))

val longest_capitalized = longest_string1 o only_capitals 


fun rev_string s =

    (implode o rev o explode) s 


fun first_answer function y =

    case y of 
        [] => raise NoAnswer
      | x::xs => case function x of 
                    NONE => first_answer function xs
                  | SOME z => z    


fun all_answers f y =

    let
        fun answer f y acc =
            case y of 
                 [] => acc
               | x::xs => (case f x of 
                      NONE => answer f xs acc
                    | SOME z => (case acc of
                                     NONE   => answer f xs (SOME z)
                                   | SOME t => answer f xs (SOME (t @ z))))
    in
        case y of
         [] => SOME []
        | _ => answer f y NONE
    end


fun count_wildcards x =

    g (fn _ => 1) (fn _ => 0) x 


fun count_wild_and_variable_lengths x =

    g (fn _ => 1) (fn s => String.size s) x


fun count_some_var (s, p) =

    g (fn _ => 0) (fn x => if s=x then 1 else 0) p


fun check_pat p =

    let
        fun distinct_checker x =
            case x of
                [] => true
              | xs :: xs' => if List.exists (fn px => px = xs) xs'
                             then false
                             else distinct_checker xs'

        fun list_maker x =
            case x of
                Variable s      => [s]
              | TupleP ps       =>  List.foldl (fn (p, i) => list_maker p @ i) [] ps
              | ConstructorP (_, p) => list_maker p  
              | _               => [] 
    in
       (distinct_checker o list_maker) p 
    end


fun match (v, p) = 

    case p of 
        Wildcard          => SOME []
	  | Variable x        => SOME [(x, v)]
	  | TupleP ps         => (case v of Tuple vs => all_answers match (ListPair.zip (vs, ps)) | _ => NONE)
	  | ConstructorP(s, x) => (case v of Constructor (n, y) => if n=s then match (y, x) else NONE | _ => NONE)
      | UnitP             => (case v of Unit => SOME [] | _ => NONE)
      | ConstP x          => (case v of Const y => if x=y then SOME [] else NONE | _ => NONE)
	  

fun first_match v ps =
    let
        fun curry y = match (v, y)
    in
    SOME (first_answer curry ps)
    handle NoAnswer => NONE 
    end
