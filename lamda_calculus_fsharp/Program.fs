// For more information see https://aka.ms/fsharp-console-apps

// https://www.youtube.com/playlist?list=PLfzJKXh_D71QOtpol6UIguWDUj4JiYWoj

// https://www.youtube.com/watch?v=hC9U59a1el0&list=PLfzJKXh_D71QOtpol6UIguWDUj4JiYWoj&index=6

(*
    Examples:

    \x.x                            => \x.x

    x                               => error!!!!

    (\x.x \y.y)                     => \y.y

    ((\x.\y.x  \a.(a a))  \b.b)    => \a.(a a)
*)

// Define the alphabet of valid variable characters
let alphabet = ['a'..'z'] @ ['A'..'Z']

type Token =
    | LParen
    | RParen
    | Lambda
    | Dot
    | Variable of char

let rec tokenize (text: char list) =
    match text with
        | [] -> []
        | '('::rest -> LParen::tokenize rest
        | ')'::rest -> RParen::tokenize rest
        | '.'::rest -> Dot::tokenize rest
        | '\\'::rest -> Lambda::tokenize rest
        | c::rest ->
            (if List.contains c alphabet
            then [Variable c]
            else []) @ tokenize rest

type Term = 
    | VariableTerm of char
    | LambdaTerm of (char * Term)
    | ClosureTerm of (char * Term * Env)
    | ApplicationTerm of (Term * Term)
and Env = (char * Term) list


let rec parseSingle (tokens: Token list): (Term * Token list) =
    match tokens with
        | (Variable name::rest) -> VariableTerm name, rest
        | (Lambda::Variable arg::Dot::bodyCode) ->
            let body, rest = parseSingle bodyCode

            LambdaTerm (arg, body), rest

        | LParen::code ->
            let fn, afterFirst = parseSingle code
            let value, afterValue = parseSingle afterFirst

            match afterValue with
                | RParen::rest -> ApplicationTerm (fn, value), rest
                | _ -> failwith "Expected )"

        | _ -> failwith "Bad Parse"

let parse (tokens: Token list) =
    fst <| parseSingle tokens

let rec evalInEnvironment (env: Env) (term: Term): Term =
    match term with
        | VariableTerm name ->
            match List.tryFind (fun (aName, term) -> aName = name) env with
                | Some (_, term) -> term
                | None -> failwith "Couldn't find a term by name"
        | LambdaTerm (arg, body) ->
            ClosureTerm (arg, body, env)
        | ApplicationTerm (fn, value) ->
            match evalInEnvironment env fn with
                | ClosureTerm (arg, body, closedEnv) ->
                    let evaluatedValue = evalInEnvironment env value
                    let newEnvironment = (arg, evaluatedValue)::closedEnv @ env

                    evalInEnvironment newEnvironment body
                | _ -> failwith "Cannot apply something given"
        | closure -> closure

let eval (term: Term): Term =
    evalInEnvironment [] term

let rec pretty (term: Term): char list =
    match term with
        | VariableTerm name -> [name]
        | LambdaTerm (arg, body) -> '\\' :: arg :: '.' :: (pretty body)
        | ApplicationTerm (fn, value) -> 
            '(' :: (pretty fn) @ [' '] @(pretty value) @ [')']
        | ClosureTerm (arg, body, _) -> 
            // For pretty printing, treat ClosureTerm as LambdaTerm
            '\\' :: arg :: '.' :: (pretty body)

let interp (characters: char list): char list =
    characters
        |> tokenize
        |> parse
        |> eval
        |> pretty

(* you can define interp without the parameter characters *)
(*
let interp2 char list -> char list =
    tokenize
        >> parse
        >> eval
        >> pretty
*)

let interpString: string -> string =
    List.ofSeq
        >> interp
        >> List.map string
        >> String.concat ""

[<EntryPoint>]
let main argv =    
    (* x => error!!!! *)
    //let result = interpString "x" // "Couldn't find a term by name"
    //printfn "%A" result

    (* \x.x => \x.x *)
    let result = interpString "\\x.x" 
    printfn "%A" result

    (* (\x.x \y.y) => \y.y *)
    let result = interpString "(\\x.x \\y.y)"
    printfn "%A" result

    (*((\x.\y.x  \a.(a a))  \b.b) => \a.(a a)*)
    let result = interpString "((\\x.\\y.x  \\a.(a a))  \\b.b)"
    printfn "%A" result

    0
