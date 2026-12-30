using System;
using System.Runtime.InteropServices;
using System.Windows.Forms;
using MakeStudio;

// Build: dotnet build -c Release
// Copy the DLL into a folder of its own in "plugins", below the program folder, and start it again.

// The namespace must be the name of the DLL
namespace jpl.plugin.%PLUGINIDENTIFIER%
{
    // Make Studio looks for this class
    [ComVisible(true)]
    public class JMPlugin
    {
        internal const string Category = "%PLUGINCATEGORY%";
        internal static IJApplication5 App;
        internal static bool Canceled;

        public string Name { get { return "%PLUGINNAME%"; } }
        public string Author { get { return "%PLUGINAUTHOR%"; } }
        public string Description { get { return "%PLUGINHINT%"; } }
        // Names of plugins which must be loaded first, separated by ";"
        public string RequiredPlugins { get { return ""; } }
        public int MajorVersion { get { return 1; } }
        public int MinorVersion { get { return 0; } }

        public int RegisterPlugin(IJApplication5 application)
        {
            App = application;
            // One line for every command: name, hint, category, image,
            // extensions of files for drag and drop, -1, callback
            App.AddCommandType("%COMMANDNAME%", "", Category, null, "", -1,
                new Plugin%COMMANDIDENTIFIER%Callback());
{$IFDEF BLOCKMENUACTION}
            // A path before the caption selects the menu, otherwise "Extra"
            App.AddMenuAction("ac%PLUGINIDENTIFIER%Test",
                "%MENUACTIONPATH%%TESTACTIONCAPTION%", "", null, new MenuCallback());
{$ENDIF BLOCKMENUACTION}
            App.AddCreditInfo(Name + " by " + Author);
            App.AddAdditionalInfo(Description);
            return 0;
        }

        public int UnregisterPlugin()
        {
            App = null;
            return 0;
        }

        public void AfterAllPluginsLoaded() { }
    }
{$IFDEF BLOCKMENUACTION}

    [ComVisible(true)]
    public class MenuCallback : IActionCallback
    {
        // name: first parameter of AddMenuAction
        public void Execute(string name)
        {
            MessageBox.Show("%TESTACTIONCAPTION%", "%PLUGINNAME%");
        }
    }
{$ENDIF BLOCKMENUACTION}
}
