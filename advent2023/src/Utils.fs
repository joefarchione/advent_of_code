namespace Utils

module Utils =

    open System.Collections.Generic

    let memoize f =
        let cache = Dictionary<_, _>()

        fun x ->
            match cache.TryGetValue(x) with
            | true, res -> res
            | _ ->
                let res = f x
                cache.[x] <- res
                res

    let memoizeRec f =
        let cache = Dictionary<_, _>()

        let rec fMem x =
            match cache.TryGetValue(x) with
            | true, res -> res
            | _ ->
                let res = f fMem x // f is passed the memoized version (fMem)
                cache.[x] <- res
                res

        fMem

    let rec gcd a b = if b = 0L then a else gcd b (a % b)

    let lcm a b =
        if a = 0L || b = 0L then 0L else abs (a * b) / (gcd a b)

    let nChoose2 (s: Set<'a>) =
        let items = s |> Set.toArray

        [
            for i in 0 .. items.Length - 2 do
                for j in i + 1 .. items.Length - 1 do
                    yield items.[i], items.[j]
        ]


    [<RequireQualifiedAccess>]
    module List =
        let split on l =
            let rec aux l a =
                match l with
                | hd :: rest when hd = on -> Some(List.rev a, rest)
                | hd :: tl -> aux tl (hd :: a)
                | [] -> None

            aux l []


    [<RequireQualifiedAccess>]
    module Text =
        open System.Text.RegularExpressions

        let reMatch (s: string) (pattern: string) : Match =
            let m = Regex.Match(s, pattern)

            if m.Success then
                m
            else
                failwith (Printf.sprintf "%s not in %s" pattern s)

        let reMatches (s: string) (pattern: string) : MatchCollection =
            let m = Regex.Matches(s, pattern)

            if m.Count > 0 then
                m
            else
                failwith (Printf.sprintf "%s not in %s" pattern s)
