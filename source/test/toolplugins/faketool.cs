// Takes the place of Help & Manual, Passolo, Wise and Trubus. It writes its
// arguments beside the project (<project>.log). The name of the project decides
// what happens: "exit3" ends with this code, "nofile" creates nothing
using System;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text.RegularExpressions;

class Program
{
    static int Main(string[] args)
    {
        string exe = Assembly.GetExecutingAssembly().Location.ToLower();
        string tool = Path.GetFileNameWithoutExtension(exe);
        string folder = Path.GetFileName(Path.GetDirectoryName(exe));
        string project = args.First(a => Regex.IsMatch(a, @"\.(hmxz|lpu|wse|wsi|trgroup)$"));
        string name = Path.GetFileNameWithoutExtension(project);
        string log = "";
        foreach (string a in args) log += "[" + a.Replace(Path.GetDirectoryName(project) + "\\", "") + "]";
        if (tool == "trubusc")
            foreach (string key in new[] { "AI", "DEEPL", "AZURE" })
                log += " " + Environment.GetEnvironmentVariable("TRUBUS_" + key + "_KEY");
        File.WriteAllText(project + ".log", folder + " " + tool + " " + log);
        Console.WriteLine("working with " + name);

        Match exit = Regex.Match(name, @"exit(\d+)");
        int code = exit.Success ? int.Parse(exit.Groups[1].Value) : 0;
        if (name.Contains("nofile")) return code;
        string output = null;
        if (tool == "helpman")
        {
            Match m = Regex.Match(string.Join("\n", args), @"^/[A-Z]+=(.+)$", RegexOptions.Multiline);
            if (m.Success) output = m.Groups[1].Value;
        }
        if (tool == "wise32") output = Path.ChangeExtension(project, ".exe");
        if (tool == "wfwi")
        {
            int o = Array.IndexOf(args, "/o");
            output = o < 0 ? Path.ChangeExtension(project, ".msi") : args[o + 1];
        }
        if (tool == "trubusc") output = args[Array.IndexOf(args, "--report") + 1];
        if (output != null)
            File.WriteAllText(output, tool != "trubusc" ? "x"
                : "{\"open\": 3, \"languages\": [{\"project\": \"p\", \"language\": \"de-DE\", \"total\": 5, \"new\": 1, "
                + "\"removed\": 0, \"open\": 3, \"machineTranslated\": 0, \"review\": 0, \"openTexts\": [{\"text\": \"secret text\"}]}], "
                + "\"warnings\": [], \"errors\": [" + (code == 1 ? "\"source is missing\"" : "") + "]}");
        return code;
    }
}
