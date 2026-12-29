# Third-party software

MakeStudio is released under the [MIT License](LICENSE). Source files that carry
their own license header remain under that license. This applies in particular
to files from the JEDI era with contributions by Uwe Schuster, which stay under
the Mozilla Public License 1.1.

The libraries below are not part of this repository unless noted. Install them
in your Delphi IDE before you build MakeStudio.

## Libraries compiled into MakeStudio

| Library | Used by | Source | License |
|---|---|---|---|
| JEDI Code Library (JCL) | Main program, most plugins | <https://github.com/project-jedi/jcl> | MPL 1.1 |
| JEDI Visual Component Library (JVCL) | Main program, most plugins | <https://github.com/project-jedi/jvcl> | MPL 1.1 |
| SynEdit (TurboPack) | Program (text view), Pascal Script plugin (script editor), Utils plugin (batch editor) | <https://github.com/TurboPack/SynEdit> | MPL 1.1, alternatively LGPL 2.1 or later |
| RemObjects Pascal Script | Pascal Script plugin | <https://github.com/remobjects/pascalscript> | RemObjects Pascal Script license (zlib style) |
| DelphiZip (TZipMaster) | ZIP plugin | <https://github.com/geoffsmith82/delphizip> | DelphiZip license (BSD style) |
| Indy | E-mail plugin | Included in Delphi, <https://github.com/IndySockets/Indy> | Indy Modified BSD or MPL 1.1 |

This product is made using RemObjects Pascal Script, which can be found at
<https://github.com/remobjects/pascalscript>.

## Third-party files in this repository

| Files | Used by | Author | License |
|---|---|---|---|
| `source/framework/gnugettext.pas` | Main program (translations) | Lars B. Dybdahl and others, [dxgettext](https://sourceforge.net/projects/dxgettext/), changed by Burkhard Schranz | BSD style, see the header of the file |
| `source/plugins/pluginversion/unit*.pas` (in part) | Version resource plugin | Colin Wilson | MPL 1.1 |
| `source/plugins/pluginversion/GIFImage.pas` | Version resource plugin | Anders Melander | "Conditions of use" in the release notes of the unit; not included here |
| `source/plugins/pluginzip/Dll/DelZip*.dll` | ZIP plugin | DelphiZip | DelphiZip license (BSD style) |
| `source/plugins/plugincvs/sharpcvslib` | CVS plugin (not part of the setup) | ICSharpCode | GPL with linking exception, see `src/doc/license.html` in that folder |

## Optional tools

These programs are called by MakeStudio or used to build it. They are not
distributed with it.

| Tool | Purpose | Source |
|---|---|---|
| Inno Setup 6 or 7 | Creates the setup | <https://jrsoftware.org/isinfo.php> |
| Microsoft HTML Help Workshop | Compiles the help files | <https://www.helpandmanual.com/downloads_mscomp.html> |
| Help & Manual | Edits the help | <https://www.helpandmanual.com> |
