// Example of a plugin in C#, see README.md
// Copyright (c) 2026 Burkhard Schranz, released under the MIT License

using System;
using System.Drawing;
using System.Runtime.InteropServices;
using System.Windows.Forms;
using MakeStudio;

// The namespace must be the name of the DLL
namespace jpl.example.csharp
{
    // Make Studio looks for this class
    [ComVisible(true)]
    public class JMPlugin
    {
        internal static IJApplication7 App;
        internal static bool Canceled;

        public string Name { get { return "C# example"; } }
        public string Author { get { return "Make Studio"; } }
        public string Description { get { return "Example of a plugin in C#"; } }
        public string RequiredPlugins { get { return ""; } }
        public int MajorVersion { get { return 1; } }
        public int MinorVersion { get { return 0; } }

        public int RegisterPlugin(IJApplication7 application)
        {
            App = application;
            App.AddCommandType("C# example", "Counts characters", "Examples",
                null, "", -1, new CountCallback());
            return 0;
        }

        public int UnregisterPlugin()
        {
            App = null;
            return 0;
        }

        public void AfterAllPluginsLoaded() { }
    }

    [ComVisible(true)]
    public class CountCallback : ICommandCallback
    {
        // A new object for every command in the script
        public object CreateCommand() { return new CountCommand(); }
        public void SetCanceled(bool canceled) { JMPlugin.Canceled = canceled; }
        // Name of the command in the script. It must not be changed later
        public string GetIdentifier() { return "csharp.count"; }
    }

    [ComVisible(true)]
    public class CountCommand : ICommand2
    {
        private string caption = "Count characters";
        private string text = "";

        public bool ExecuteItem()
        {
            // Empty texts from Make Studio are null in C#
            string value = JMPlugin.App.GetVariables().ReplaceVarsInString(text) ?? "";
            // The message is shown as error and is available in ErrorMessage
            if (value == "")
                throw new ArgumentException("The text is empty");
            JMPlugin.App.LogMessage("Characters in \"" + value + "\": " + value.Length);
            if (value.Trim() != value)
                JMPlugin.App.AddMessage(MessageKind.Warning, "Spaces at the beginning or end are counted", "", "", 0);
            JMPlugin.App.SetResult(value.Length);
            return true;
        }

        public bool EditItem()
        {
            using (Form form = new Form())
            {
                TextBox edit = new TextBox { Left = 12, Top = 32, Width = 360, Text = text };
                Button ok = new Button { Left = 12, Top = 68, Text = "OK", DialogResult = DialogResult.OK };
                Button cancel = new Button { Left = 96, Top = 68, Text = "Cancel", DialogResult = DialogResult.Cancel };
                form.Text = "C# example";
                form.ClientSize = new Size(384, 104);
                form.FormBorderStyle = FormBorderStyle.FixedDialog;
                form.MinimizeBox = form.MaximizeBox = form.ShowInTaskbar = false;
                form.StartPosition = FormStartPosition.CenterScreen;
                form.Controls.Add(new Label { Left = 12, Top = 12, AutoSize = true, Text = "&Text:" });
                form.Controls.AddRange(new Control[] { edit, ok, cancel });
                form.AcceptButton = ok;
                form.CancelButton = cancel;
                if (form.ShowDialog() != DialogResult.OK)
                    return false;
                text = edit.Text;
                return true;
            }
        }

        // Shown in the editor, "caption:" in a script changes it
        public string GetCaption() { return caption; }
        public void SetCaption(string value) { caption = value ?? ""; }
        public string GetPreviewText() { return text; }

        public int GetParamCount() { return 1; }
        public string GetParamName(int index) { return "Text"; }
        public string GetParamValue(string name) { return name == "Text" ? text : ""; }
        public void SetParamValue(string name, string value) { if (name == "Text") text = value ?? ""; }

        public void SetFilename(string filename) { }
        public object Notify(string notification, object parameter) { return 0; }
        public object GetProperties() { return null; }
        public bool GetOwnerDraw() { return false; }
        public int MeasureItem(int handle, bool briefView) { return -1; }
        public bool DrawItem(int handle, int left, int top, int right, int bottom,
            bool selected, bool briefView, uint backColor) { return false; }
    }
}
