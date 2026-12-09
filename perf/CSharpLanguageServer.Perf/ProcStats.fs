/// CPU and memory of a process tree, read from /proc (Linux only).
module CSharpLanguageServer.Perf.ProcStats

open System
open System.Collections.Generic
open System.IO
open System.Runtime.InteropServices

[<DllImport("libc", SetLastError = true)>]
extern int64 sysconf(int name)

let private scClkTck = 2 // _SC_CLK_TCK on Linux

let clockTicks =
    try
        match sysconf scClkTck with
        | n when n > 0L -> float n
        | _ -> 100.0
    with _ ->
        100.0

/// pid -> (ppid, cpu seconds) for every process.
let procTable () : Dictionary<int, int * float> =
    let table = Dictionary<int, int * float>()

    for dir in Directory.EnumerateDirectories "/proc" do
        match Int32.TryParse(Path.GetFileName dir) with
        | true, pid ->
            try
                let raw = File.ReadAllText(Path.Combine(dir, "stat"))
                // the command name in parentheses may contain spaces: split after the last ')'
                let rest =
                    raw.Substring(raw.LastIndexOf ')' + 2).Split(' ', StringSplitOptions.RemoveEmptyEntries)

                table[pid] <- (int rest[1], (float (int64 rest[11]) + float (int64 rest[12])) / clockTicks)
            with _ ->
                ()
        | _ -> ()

    table

/// (cpu seconds of root, cpu seconds of root and all its descendants).
let treeCpu (root: int) : float * float =
    let table = procTable ()
    let children = Dictionary<int, ResizeArray<int>>()

    for KeyValue(pid, (ppid, _)) in table do
        match children.TryGetValue ppid with
        | true, l -> l.Add pid
        | _ -> children[ppid] <- ResizeArray [ pid ]

    let mutable total = 0.0
    let stack = Stack<int>([ root ])

    while stack.Count > 0 do
        let pid = stack.Pop()

        match table.TryGetValue pid with
        | true, (_, cpu) -> total <- total + cpu
        | _ -> ()

        match children.TryGetValue pid with
        | true, l ->
            for c in l do
                stack.Push c
        | _ -> ()

    let rootCpu =
        match table.TryGetValue root with
        | true, (_, cpu) -> cpu
        | _ -> 0.0

    rootCpu, total

let childrenOf (pid: int) : int list =
    [ for KeyValue(p, (pp, _)) in procTable () do
          if pp = pid then
              yield p ]

/// (peak RSS MB, current RSS MB).
let memMb (pid: int) : float * float =
    let mutable hwm = 0.0
    let mutable rss = 0.0

    try
        for line in File.ReadLines(sprintf "/proc/%d/status" pid) do
            let i = line.IndexOf ':'

            if i > 0 then
                let key = line.Substring(0, i)

                let kb () =
                    float (line.Substring(i + 1).Trim().Split(' ')[0]) / 1024.0

                if key = "VmHWM" then
                    hwm <- kb ()
                elif key = "VmRSS" then
                    rss <- kb ()
    with _ ->
        ()

    hwm, rss
