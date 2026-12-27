using System;
using System.Drawing;
using System.Runtime.InteropServices;
using System.Windows.Forms;
using MakeStudio;

// To register the command, add this to JMPlugin.RegisterPlugin:
//   App.AddCommandType("%COMMANDNAME%", "", Category, null, "", -1,
//       new Plugin%COMMANDIDENTIFIER%Callback());

namespace jpl.plugin.%PLUGINIDENTIFIER%
{
    [ComVisible(true)]
    public class Plugin%COMMANDIDENTIFIER%Callback : ICommandCallback
    {
        // A new object for every command in the script
        public object CreateCommand() { return new Plugin%COMMANDIDENTIFIER%(); }
        public void SetCanceled(bool canceled) { JMPlugin.Canceled = canceled; }
        // Name of the command in the script. It must not be changed later
        public string GetIdentifier() { return "%PLUGINIDENTIFIER%.%COMMANDIDENTIFIER%"; }
    }

    [ComVisible(true)]
    public class Plugin%COMMANDIDENTIFIER% : ICommand2
    {
        private string caption = "%COMMANDNAME%";
{$IFDEF BLOCKSAMPLEVAR}
        private string testValue = "%SAMPLEVARVALUE%";
{$ENDIF BLOCKSAMPLEVAR}

        public bool ExecuteItem()
        {
            JMPlugin.App.LogMessage("Executing %COMMANDNAME%...");
{$IFDEF BLOCKSAMPLEVAR}
            // Variables like %NAME% in the value. Empty texts from Make Studio are null
            string value = JMPlugin.App.GetVariables().ReplaceVarsInString(testValue) ?? "";
            // An exception is an error of the command, its message is shown to the user
            if (value == "")
                throw new ArgumentException("The value is empty");
            JMPlugin.App.LogMessage("Value: " + value);
            // "result: NAME" in a script saves it in a variable
            JMPlugin.App.SetResult(value);
{$ENDIF BLOCKSAMPLEVAR}
            return true;
        }

        // Dialog, returns true if something was changed
        public bool EditItem()
        {
{$IFDEF BLOCKSAMPLEVAR}
            using (Form form = new Form())
            {
                TextBox edit = new TextBox { Left = 12, Top = 32, Width = 360, Text = testValue };
                Button ok = new Button { Left = 12, Top = 68, Text = "Ok", DialogResult = DialogResult.OK };
                Button cancel = new Button { Left = 96, Top = 68, Text = "Cancel", DialogResult = DialogResult.Cancel };
                form.Text = "%COMMANDNAME%";
                form.ClientSize = new Size(384, 104);
                form.FormBorderStyle = FormBorderStyle.FixedDialog;
                form.MinimizeBox = form.MaximizeBox = form.ShowInTaskbar = false;
                form.StartPosition = FormStartPosition.CenterScreen;
                form.Controls.Add(new Label { Left = 12, Top = 12, AutoSize = true, Text = "&Value:" });
                form.Controls.AddRange(new Control[] { edit, ok, cancel });
                form.AcceptButton = ok;
                form.CancelButton = cancel;
                if (form.ShowDialog() != DialogResult.OK)
                    return false;
                testValue = edit.Text;
            }
{$ENDIF BLOCKSAMPLEVAR}
            return true;
        }

        // Shown in the editor, "caption:" in a script changes it
        public string GetCaption() { return caption; }
        public void SetCaption(string value) { caption = value ?? ""; }

        // The settings of the command in the script
{$IFDEF BLOCKSAMPLEVAR}
        public string GetPreviewText() { return testValue; }
        public int GetParamCount() { return 1; }
        public string GetParamName(int index) { return "%SAMPLEVARNAME%"; }
        public string GetParamValue(string name) { return name == "%SAMPLEVARNAME%" ? testValue : ""; }
        public void SetParamValue(string name, string value)
        {
            if (name == "%SAMPLEVARNAME%")
                testValue = value ?? "";
        }
{$ENDIF BLOCKSAMPLEVAR}
{$IFNDEF BLOCKSAMPLEVAR}
        public string GetPreviewText() { return ""; }
        public int GetParamCount() { return 0; }
        public string GetParamName(int index) { return ""; }
        public string GetParamValue(string name) { return ""; }
        public void SetParamValue(string name, string value) { }
{$ENDIF BLOCKSAMPLEVAR}

        // Used if a file is dropped on the list of commands
        public void SetFilename(string filename) { }
        public object Notify(string notification, object parameter) { return 0; }
        public object GetProperties() { return null; }
        // Drawn by Make Studio
        public bool GetOwnerDraw() { return false; }
        public int MeasureItem(int handle, bool briefView) { return -1; }
        public bool DrawItem(int handle, int left, int top, int right, int bottom,
            bool selected, bool briefView, uint backColor) { return false; }
    }
}
