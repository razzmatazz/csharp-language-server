# Diagnosing

To diagnose issues, run `csharp-ls diagnose` from your console in the solution's
directory (ensure the `csharp-ls` dotnet tool is installed). This command
attempts to load the solution in the current directory and will emit diagnostic
output to the console. If the directory has more than one solution, name the one
to load with `--solution` (`-s`), e.g. `csharp-ls diagnose --solution App.slnx`.
