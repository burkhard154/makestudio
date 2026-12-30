// Interfaces of Make Studio for plugins, see source/framework/makestudio_TLB.pas.
// Copy this file into every C# plugin, no other reference is needed.
//
// The order of the methods must not be changed. An interface which extends
// another one repeats its methods, this is a rule of .NET for COM.
//
// Copyright (c) 2026 Burkhard Schranz, released under the MIT License

using System;
using System.Runtime.InteropServices;

namespace MakeStudio
{
    public enum MakeKind { Gui = 0, CommandLine = 1, Server = 2 }

    public enum MessageKind { Error = 0, Warning = 1, Hint = 2 }

    public enum VarType { String = 0, Bool = 1, Integer = 2, Float = 3, Dispatch = 4 }

    /// <summary>Make Studio 5. Older versions only know some of the methods,
    /// they are not supported by this declaration.</summary>
    [ComImport, Guid("B27E4A95-1C6D-4F83-8A0E-73D95C4F1B62")]
    [InterfaceType(ComInterfaceType.InterfaceIsDual)]
    public interface IJApplication7
    {
        bool LoadFromFile(string filename);
        void Run();
        void AddCommandType(string name, string hint, string category,
            [MarshalAs(UnmanagedType.IDispatch)] object bitmap,
            string dragDropFileExtensions, int compatibilityIndex,
            [MarshalAs(UnmanagedType.IDispatch)] object callback);
        void AddMenuAction(string name, string caption, string hint,
            [MarshalAs(UnmanagedType.IDispatch)] object bitmap,
            [MarshalAs(UnmanagedType.IDispatch)] object callback);
        void LogMessage(string value);
        void AddAdditionalInfo(string value);
        void AddCreditInfo(string value);
        string GetApplicationRegKey();
        string GetApplicationDataFolder();
        void AddCommandCategory(string caption,
            [MarshalAs(UnmanagedType.IDispatch)] object picture);
        IVars GetVariables();
        /// <summary>Returns the exit code. Without a callback the output is
        /// written to the log.</summary>
        int ExecCmdLine(string app, string args, string folder, IExecCallback callback);
        void ShowHelp(string topic);
        void SetStatus(string text);
        void AddCommandByFile(string filename);
        void AddCommand(string commandId);
        // IJApplication2
        MakeKind GetMakeKind();
        int GetApplicationHandle();
        string GetApplicationLanguage();
        // IJApplication3
        void SetErrorInfo(int code, string text);
        // IJApplication4
        bool GetResultWanted();
        /// <summary>Text, number or bool for "result:" in the script.</summary>
        void SetResult(object value);
        // IJApplication5
        /// <summary>For text which is written to a file: passwords are not
        /// replaced, the next program gets them as environment variables.</summary>
        string ReplaceVarsExceptSecrets(string text);
        // IJApplication6
        /// <summary>For the list of messages. An error does not stop the
        /// script, for this ExecuteItem returns false or throws.</summary>
        void AddMessage(MessageKind kind, string text, string code, string filename, int line);
        // IJApplication7
        /// <summary>Texts and whole numbers. Use an own section, for example
        /// @"plugins\myplugin". They are in the registry or, if Make Studio
        /// runs from a stick, in a file beside it.</summary>
        object ReadSetting(string section, string name, object defaultValue);
        void WriteSetting(string section, string name, object value);
        /// <summary>True: nothing should be stored on the computer.</summary>
        bool GetIsPortable();
    }

    [ComImport, Guid("08E22200-8DFB-4F72-A339-DB2DDB258FE8")]
    [InterfaceType(ComInterfaceType.InterfaceIsDual)]
    public interface IVars
    {
        int GetCount();
        object GetValue(string name);
        void SetValue(string name, object value);
        object GetValueByIndex(int index);
        void SetValueByIndex(int index, object value);
        string GetName(int index);
        void AddVar(string name);
        void DeleteVar(string name);
        int IndexOfVar(string name);
        bool VarExists(string name);
        VarType BaseDataType(string name);
        string ReplaceVarsInString(string value);
    }

    [ComImport, Guid("BA02E57D-A446-44AE-827B-35E275C80271")]
    [InterfaceType(ComInterfaceType.InterfaceIsDual)]
    public interface ICommand2
    {
        /// <summary>Only for OwnerDraw.</summary>
        int MeasureItem(int handle, bool briefView);
        /// <summary>Shows the dialog. True: something was changed.</summary>
        bool EditItem();
        /// <summary>Executes the command. False or an exception is an error.</summary>
        bool ExecuteItem();
        /// <summary>Only for OwnerDraw.</summary>
        bool DrawItem(int handle, int left, int top, int right, int bottom,
            bool selected, bool briefView, uint backColor);
        /// <summary>A file was dropped on the list of commands.</summary>
        void SetFilename(string filename);
        string GetCaption();
        void SetCaption(string value);
        // The parameters are saved in the script
        string GetParamValue(string name);
        void SetParamValue(string name, string value);
        string GetParamName(int index);
        int GetParamCount();
        bool GetOwnerDraw();
        string GetPreviewText();
        object Notify(string notification, object parameter);
        [return: MarshalAs(UnmanagedType.IDispatch)]
        object GetProperties();
    }

    [ComImport, Guid("B9BFA24F-B70B-4FA2-AF6E-8BB796A0AE3E")]
    [InterfaceType(ComInterfaceType.InterfaceIsDual)]
    public interface ICommandCallback
    {
        [return: MarshalAs(UnmanagedType.IDispatch)]
        object CreateCommand();
        /// <summary>The user stopped the program.</summary>
        void SetCanceled(bool canceled);
        string GetIdentifier();
    }

    [ComImport, Guid("D1697D20-4E2F-4B3C-B39C-C6B96C78D55B")]
    [InterfaceType(ComInterfaceType.InterfaceIsDual)]
    public interface IActionCallback
    {
        void Execute(string action);
    }

    [ComImport, Guid("9722F0A3-D7EC-4DD6-880C-3C2DDE25259D")]
    [InterfaceType(ComInterfaceType.InterfaceIsDual)]
    public interface IExecCallback
    {
        void CaptureOutput(string line, ref bool aborted);
    }
}
