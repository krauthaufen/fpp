// Run with: dotnet fsi --reference:src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll tests/tooling/command-generator-protocol.fsx
open System
open System.IO
open System.Reflection
let work = Path.Combine(Path.GetTempPath(), "fpp-generator-protocol-" + Guid.NewGuid().ToString("N"))
Directory.CreateDirectory work |> ignore
try
    let first = Path.Combine(work,"first.fpp")
    let app = Path.Combine(work,"app.fpp")
    File.WriteAllText(first,"module First\nlet value = 1\n")
    let original = "module App\nlet value = 0\n"
    File.WriteAllText(app,original)
    let command = Path.Combine(work,"generator.py")
    File.WriteAllText(command,"import json,sys\na,b=sys.argv[1:]\nprint('#!fpp-generator-v1')\nprint(json.dumps({'files':[{'path':'new.fpp','after':a,'source':'module Generated\\nlet value = 42\\n'},{'path':b,'source':'module App\\nlet value = Generated.value\\n'}]}))\n")
    let workspace () =
        let w = Fpp.Workspace()
        w.SetFileText first (File.ReadAllText first)
        w.SetFileText app original
        w
    let run (w:Fpp.Workspace) =
        typeof<Fpp.Workspace>.GetMethod("RunGenerators",BindingFlags.Instance ||| BindingFlags.NonPublic).Invoke(w,[||]) |> ignore
    let check name condition = if not condition then failwith name else printfn "PASS %s" name
    let w = workspace()
    w.AddCommandGenerator("test","python3 " + command,work)
    run w
    check "replacement" (w.FileText(app).Contains("Generated.value"))
    check "insertion order" (w.ProjectFiles.Length=3 && w.ProjectFiles.[0]=first && w.ProjectFiles.[2]=app)
    check "disk unchanged" (File.ReadAllText app=original)
    check "no diagnostics" w.PluginErrors.IsEmpty
    run w
    check "repeat does not duplicate generated files" (w.ProjectFiles.Length=3 && w.PluginErrors.IsEmpty)
    let invalid = Path.Combine(work,"invalid.py")
    File.WriteAllText(invalid,"import json,sys\nprint('#!fpp-generator-v1')\nprint(json.dumps({'files':[{'path':sys.argv[2],'source':'bad'},{'path':'new.fpp','source':'bad','after':'missing.fpp'}]}))\n")
    let bad = workspace()
    bad.AddCommandGenerator("bad","python3 " + invalid,work)
    run bad
    check "invalid response reported" (not bad.PluginErrors.IsEmpty)
    check "invalid response is atomic" (bad.FileText app=original && bad.ProjectFiles.Length=2)
    let conflict = workspace()
    conflict.AddCommandGenerator("one","python3 " + command,work)
    conflict.AddCommandGenerator("two","python3 " + command,work)
    run conflict
    check "conflicting generators rejected" (conflict.PluginErrors |> List.exists (fun x -> x.Contains("both write")))
    let mixed = workspace()
    mixed.AddGenerator { Fpp.Core.Plugins.Generator.GName="native"; GAfter=None; Generate=fun _ -> [first,Fpp.Core.Plugins.Source "module First\nlet value = 2\n"] }
    mixed.AddCommandGenerator("external","python3 " + command,work)
    run mixed
    run mixed
    check "native and external rewrites survive repeated generation" (mixed.PluginErrors.IsEmpty && mixed.FileText(first).Contains("value = 2") && mixed.FileText(app).Contains("Generated.value"))
    let conditional = Path.Combine(work,"conditional.py")
    File.WriteAllText(conditional,"import json,sys\nprint('#!fpp-generator-v1')\nprint(json.dumps({'files':[{'path':sys.argv[2],'source':'module App\\n#if TEST\\nlet value = 42\\n#else\\nlet value = Missing.value\\n#endif\\n'}]}))\n")
    let defined = workspace()
    defined.Defines <- ["TEST"]
    defined.AddCommandGenerator("conditional","python3 " + conditional,work)
    run defined
    check "replacements respect project defines" (defined.PluginErrors.IsEmpty && defined.FileText(app).Contains("42") && not(defined.FileText(app).Contains("Missing")))
    let legacy = Path.Combine(work,"legacy.py")
    File.WriteAllText(legacy,"print('module Legacy\\nlet value = 7')\n")
    let old = workspace()
    old.AddCommandGenerator("legacy","python3 " + legacy,work)
    run old
    check "legacy source response preserved" (old.PluginErrors.IsEmpty && old.GeneratedFiles.Length=1)
finally
    Directory.Delete(work,true)
