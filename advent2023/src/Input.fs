module Advent2023.Input

open System
open System.IO
open System.Net.Http

let private home = Environment.GetEnvironmentVariable("HOME")
let private aocDir = Path.Combine(home, "aoc")
let private cookiePath = Path.Combine(aocDir, ".aoc_cookie")

let private fetch (year: int) (day: int) =
    let cookie = (File.ReadAllText cookiePath).Trim()
    use handler = new HttpClientHandler(UseCookies = false)
    use client = new HttpClient(handler)
    let url = sprintf "https://adventofcode.com/%d/day/%d/input" year day
    use req = new HttpRequestMessage(HttpMethod.Get, url)
    req.Headers.Add("Cookie", "session=" + cookie)
    req.Headers.TryAddWithoutValidation("User-Agent", "github.com/joefarchione/advent_of_code by jfarchione@gmail.com") |> ignore
    let resp = client.Send(req)
    resp.EnsureSuccessStatusCode() |> ignore
    use reader = new StreamReader(resp.Content.ReadAsStream())
    reader.ReadToEnd()

let get (year: int) (day: int) : string =
    let yearDir = Path.Combine(aocDir, string year)
    let filePath = Path.Combine(yearDir, sprintf "day%d.txt" day)
    if File.Exists filePath then
        (File.ReadAllText filePath).TrimEnd('\n', '\r')
    else
        let text = fetch year day
        Directory.CreateDirectory(yearDir) |> ignore
        File.WriteAllText(filePath, text)
        text.TrimEnd('\n', '\r')

let lines (input: string) : string[] =
    input.Split([| '\n' |]) |> Array.map (fun s -> s.TrimEnd('\r'))
