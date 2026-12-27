// Example of a Make Studio plugin in C++. It adds the command "cpp.count", which
// returns the length of a text.
//
// Copyright (c) 2026 Burkhard Schranz, released under the MIT License

#include <windows.h>
#include <oleauto.h>
#include <string>

// Creates makestudio.tlh with the interfaces
#import "makestudio.tlb" raw_interfaces_only named_guids no_namespace

static IJApplication5 *App = nullptr;
static bool Canceled = false;

// Empty texts from Make Studio are null
static std::wstring FromBstr(BSTR value)
{
    return value ? std::wstring(value, SysStringLen(value)) : std::wstring();
}

static HRESULT ToBstr(const std::wstring &value, BSTR *result)
{
    *result = SysAllocStringLen(value.data(), (UINT)value.size());
    return *result ? S_OK : E_OUTOFMEMORY;
}

// "return Fail(...)" is an error of the command, its message is shown to the
// user. C++ exceptions must not leave the methods
static HRESULT Fail(const wchar_t *message)
{
    ICreateErrorInfo *create = nullptr;
    if (SUCCEEDED(CreateErrorInfo(&create)))
    {
        IErrorInfo *info = nullptr;
        create->SetDescription(const_cast<LPOLESTR>(message));
        if (SUCCEEDED(create->QueryInterface(IID_PPV_ARGS(&info))))
        {
            SetErrorInfo(0, info);
            info->Release();
        }
        create->Release();
    }
    return E_FAIL;
}

// IUnknown and IDispatch. Make Studio only calls the interfaces directly, so
// IDispatch needs no names
template <class Interface>
class Object : public Interface
{
    LONG count = 1;

public:
    virtual ~Object() {}
    virtual bool Has(REFIID id) = 0;

    STDMETHODIMP QueryInterface(REFIID id, void **result) override
    {
        if (!result)
            return E_POINTER;
        *result = nullptr;
        if (id != IID_IUnknown && id != IID_IDispatch && !Has(id))
            return E_NOINTERFACE;
        *result = static_cast<Interface *>(this);
        AddRef();
        return S_OK;
    }
    STDMETHODIMP_(ULONG) AddRef() override { return InterlockedIncrement(&count); }
    STDMETHODIMP_(ULONG) Release() override
    {
        ULONG rest = InterlockedDecrement(&count);
        if (rest == 0)
            delete this;
        return rest;
    }
    STDMETHODIMP GetTypeInfoCount(UINT *value) override { *value = 0; return S_OK; }
    STDMETHODIMP GetTypeInfo(UINT, LCID, ITypeInfo **) override { return E_NOTIMPL; }
    STDMETHODIMP GetIDsOfNames(REFIID, LPOLESTR *, UINT, LCID, DISPID *) override { return E_NOTIMPL; }
    STDMETHODIMP Invoke(DISPID, REFIID, LCID, WORD, DISPPARAMS *, VARIANT *, EXCEPINFO *, UINT *) override
    {
        return E_NOTIMPL;
    }
};

class CountCommand : public Object<ICommand2>
{
    std::wstring caption = L"Count", text;

public:
    bool Has(REFIID id) override { return id == IID_ICommand || id == IID_ICommand2; }

    STDMETHODIMP ExecuteItem(VARIANT_BOOL *result) override
    {
        *result = VARIANT_FALSE;

        // Variables like %NAME% in the text
        IVars *variables = nullptr;
        HRESULT hr = App->get_Variables(&variables);
        if (FAILED(hr))
            return hr;
        BSTR source = SysAllocString(text.c_str()), replaced = nullptr;
        hr = variables->ReplaceVarsInString(source, &replaced);
        SysFreeString(source);
        variables->Release();
        if (FAILED(hr))
            return hr;
        std::wstring value = FromBstr(replaced);
        SysFreeString(replaced);

        if (value.empty())
            return Fail(L"The text is empty");

        BSTR message = SysAllocString((L"Length: " + std::to_wstring(value.size())).c_str());
        App->LogMessage(message);
        SysFreeString(message);

        // "result: NAME" in a script saves it in a variable
        VARIANT length;
        VariantInit(&length);
        length.vt = VT_I4;
        length.lVal = (LONG)value.size();
        hr = App->SetResult(length);
        if (SUCCEEDED(hr))
            *result = VARIANT_TRUE;
        return hr;
    }

    // Shows a dialog and returns true if something was changed
    STDMETHODIMP EditItem(VARIANT_BOOL *result) override
    {
        long window = 0;
        App->get_ApplicationHandle(&window);
        MessageBoxW((HWND)(LONG_PTR)window, L"This example has no dialog. The text is set in the script:\n\n"
            L"cpp.count\n  Text: \"hello\"", L"Count", MB_ICONINFORMATION);
        *result = VARIANT_FALSE;
        return S_OK;
    }

    // The settings of the command in the script
    STDMETHODIMP get_ParamCount(long *value) override { *value = 1; return S_OK; }
    STDMETHODIMP get_ParamNames(long, BSTR *value) override { return ToBstr(L"Text", value); }
    STDMETHODIMP get_ParamValues(BSTR name, BSTR *value) override
    {
        return ToBstr(FromBstr(name) == L"Text" ? text : L"", value);
    }
    STDMETHODIMP put_ParamValues(BSTR name, BSTR value) override
    {
        if (FromBstr(name) == L"Text")
            text = FromBstr(value);
        return S_OK;
    }

    // Shown in the editor, "caption:" in a script changes it
    STDMETHODIMP get_Caption(BSTR *value) override { return ToBstr(caption, value); }
    STDMETHODIMP put_Caption(BSTR value) override { caption = FromBstr(value); return S_OK; }
    STDMETHODIMP get_PreviewText(BSTR *value) override { return ToBstr(text, value); }
    // Drawn by Make Studio
    STDMETHODIMP get_OwnerDraw(VARIANT_BOOL *value) override { *value = VARIANT_FALSE; return S_OK; }
    STDMETHODIMP MeasureItem(long, VARIANT_BOOL, long *height) override { *height = -1; return S_OK; }
    STDMETHODIMP DrawItem(long, long, long, long, long, VARIANT_BOOL, VARIANT_BOOL, OLE_COLOR,
        VARIANT_BOOL *result) override { *result = VARIANT_FALSE; return S_OK; }

    // Used if a file is dropped on the list of commands
    STDMETHODIMP SetFilename(BSTR) override { return S_OK; }
    STDMETHODIMP Notify(BSTR, VARIANT, VARIANT *result) override { VariantInit(result); return S_OK; }
    STDMETHODIMP get_Properties(IDispatch **value) override { *value = nullptr; return S_OK; }
};

class CountCallback : public Object<ICommandCallback>
{
public:
    bool Has(REFIID id) override { return id == IID_ICommandCallback; }

    // A new object for every command in the script
    STDMETHODIMP CreateCommand(IDispatch **command) override { *command = new CountCommand; return S_OK; }
    // A command which takes longer should check "Canceled"
    STDMETHODIMP SetCanceled(VARIANT_BOOL value) override { Canceled = value != VARIANT_FALSE; return S_OK; }
    // Name of the command in the script. It must not be changed later
    STDMETHODIMP GetIdentifier(BSTR *value) override { return ToBstr(L"cpp.count", value); }
};

// Functions of the DLL, see cpp_Plugin.def

extern "C" void __stdcall MakeStudioPlugin() {} // marks the DLL as a plugin
extern "C" void __stdcall GetName(wchar_t *value) { wcscpy_s(value, 255, L"C++ example"); }
extern "C" void __stdcall GetAuthor(wchar_t *value) { wcscpy_s(value, 255, L"Make Studio"); }
extern "C" void __stdcall GetDescription(wchar_t *value) { wcscpy_s(value, 255, L"Example of a plugin in C++"); }
// Names of plugins which must be loaded first, separated by ";"
extern "C" void __stdcall GetRequiredPlugins(wchar_t *value) { *value = 0; }
extern "C" int __stdcall GetMajorVersion() { return 1; }
extern "C" int __stdcall GetMinorVersion() { return 0; }
extern "C" void __stdcall AfterAllPluginsLoaded() {}

extern "C" int __stdcall RegisterPlugin(IUnknown *application)
{
    if (FAILED(application->QueryInterface(IID_IJApplication5, (void **)&App)))
        return -1; // older than Make Studio 5

    BSTR name = SysAllocString(L"Count"), hint = SysAllocString(L"Length of a text"),
        category = SysAllocString(L"Example"), extensions = SysAllocString(L"");
    CountCallback *callback = new CountCallback;
    // image, extensions of files for drag and drop, always -1, callback
    App->AddCommandType(name, hint, category, nullptr, extensions, -1, callback);
    callback->Release();
    SysFreeString(name);
    SysFreeString(hint);
    SysFreeString(category);
    SysFreeString(extensions);
    return 0;
}

extern "C" int __stdcall UnregisterPlugin()
{
    if (App)
        App->Release();
    App = nullptr;
    return 0;
}
