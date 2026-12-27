// Takes the place of gh.exe: writes its arguments into a file and answers like it
using System;
using System.IO;
using System.Text;

class Program
{
    static int Main(string[] args)
    {
        var log = new StringBuilder();
        for (int i = 0; i < args.Length; i++)
        {
            log.Append("[" + args[i] + "]");
            if (args[i] == "--notes-file") log.Append("{" + File.ReadAllText(args[++i]) + "}");
        }
        log.AppendLine(" " + Environment.GetEnvironmentVariable("GH_TOKEN"));
        File.AppendAllText(Environment.GetEnvironmentVariable("FAKEGH_LOG"), log.ToString());
        if (args[2] == "v-bad")
        {
            Console.Error.WriteLine("release not found");
            return 1;
        }
        if (args[1] == "view")
            Console.WriteLine("{\"url\":\"https://x/r\",\"tagName\":\"" + args[2] + "\",\"isDraft\":true,\"assets\":["
                + "{\"name\":\"a.b.txt\",\"url\":\"https://x/new\",\"size\":3,\"createdAt\":\"2026-12-27T10:00:01Z\"},"
                + "{\"name\":\"old.txt\",\"url\":\"https://x/old\",\"size\":4,\"createdAt\":\"2026-12-27T10:00:00Z\"}]}");
        return 0;
    }
}
