namespace Aoc.Common

open System
open System.IO
open System.Net
open System.Net.Http
open HtmlAgilityPack



module AocInput =
    let token =
        let envvar = Environment.GetEnvironmentVariable("AOC_SESSION") |> Option.ofObj

        match envvar with
        | Some v -> v
        | None -> failwith "AOC_SESSION is not set"

    let client =
        let c = new HttpClient()
        c.DefaultRequestHeaders.Add("Cookie", $"session={token}")
        c

    let fetchRaw (url: string) =
        task {
            let req = new HttpRequestMessage(HttpMethod.Get, url)
            let res = client.Send(req)
            res.EnsureSuccessStatusCode() |> ignore
            return! res.Content.ReadAsStringAsync()
        }
        |> Async.AwaitTask
        |> Async.RunSynchronously

    /// fetchHtmlBlockContents gives back the string at the given address
    let fetchHtmlBlockContent (url:string) (xpath:string) =
        let html = fetchRaw url
        let doc = HtmlDocument()
        doc.LoadHtml(html)
        let node = doc.DocumentNode.SelectSingleNode(xpath)
        WebUtility.HtmlDecode(node.InnerText)

    /// downloadExample will download the example data into the given filepath
    let downloadExample (year: int) (day: int) (filepath: string) =
        let url = $"https://adventofcode.com/{year}/day/{day}"
        let xpath = "//html/body/main/article[contains(@class, 'day-desc')]/pre/code"
        let exampleContent = fetchHtmlBlockContent url xpath
        File.WriteAllText(filepath, exampleContent) |> ignore

    /// exampleFor gives the lines of example data for the given AoC year and day
    /// this will download at need and cache in ./data/examples/{day}
    let exampleFor (year:int) (day: int) =
        let filename = $"data/example/{year}-{day}"
        if not (File.Exists filename) then
            Path.GetDirectoryName filename |> Directory.CreateDirectory |> ignore
            downloadExample year day filename |> ignore
        File.ReadLines filename


    /// downloadInput will download the user-specific input data into the given filepath
    let downloadInput (year: int) (day: int) (filepath: string) =
        let url = $"https://adventofcode.com/{year}/day/{day}/input"

        task {
            let fetcher = client.GetStreamAsync url
            use file = File.Create filepath
            use! stream = fetcher
            do! stream.CopyToAsync file
        }
        |> Async.AwaitTask
        |> Async.RunSynchronously


    /// inputFor gives the user specific data for the given AoC year and day
    /// this will download at need and cache in ./data/input/{day}
    let inputFor (year: int) (day: int) =
        let filename = $"data/input/{year}-{day}"

        if not (File.Exists filename) then
            Path.GetDirectoryName filename |> Directory.CreateDirectory |> ignore
            downloadInput year day filename |> ignore

        File.ReadAllText filename

    let splitNonEmpty (i:string) =
        i.Split("\n", System.StringSplitOptions.RemoveEmptyEntries)
            |> Seq.map (fun s -> s.Trim())


    let inputLines (year: int) (day: int) =
        inputFor year day |> splitNonEmpty



    /// remove empty lines from the given sequence
    let filterForNonEmpty lines =
        Seq.filter (fun line -> not (String.IsNullOrWhiteSpace(line)))


    /// parse the given sequence into ints
    let parseInts (lines: string seq) = lines |> Seq.map int
