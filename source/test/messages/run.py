"""Tests the errors, warnings and hints of a run (list of messages).

    python run.py <folder with ms.exe>

Runs scripts with ms.exe /result and checks the messages in the JSON file. The
compilers are only tested if they are installed.
"""
import concurrent.futures
import glob
import json
import os
import shutil
import subprocess
import sys
import tempfile

BIN = os.path.abspath(sys.argv[1])
WORK = tempfile.mkdtemp(prefix='makestudio-messages-')
ENV = dict(os.environ, APPDATA=WORK, LOCALAPPDATA=WORK)
failed = 0


def run(name, script, *params):
    folder = os.path.join(WORK, name)
    os.makedirs(folder, exist_ok=True)
    filename = os.path.join(folder, name + '.ms')
    with open(filename, 'w', encoding='utf-8') as f:
        f.write('makestudio 5\n\n' + script)
    result = os.path.join(folder, 'result.json')
    done = subprocess.run([os.path.join(BIN, 'ms.exe'), filename, *params,
                           '/unattended', '/result', result],
                          stdin=subprocess.DEVNULL, capture_output=True,
                          env=ENV, cwd=folder, timeout=100)
    with open(result, encoding='utf-8') as f:
        data = json.load(f)
    data['log'] = done.stdout.decode('cp850', 'replace')
    data['exit'] = done.returncode
    return data


def check(name, value, expected):
    global failed
    if value == expected:
        print('ok    ' + name)
    else:
        failed += 1
        print('FAIL  %s\n        expected %r\n        found    %r' %
              (name, expected, value))


def short(data, *names):
    return [tuple(m.get(n) for n in names) for m in data['messages']]


def test_warning():
    d = run('warning', 'result WARNINGS\nresult ERRORS\n'
            'set N = "3"\nwarning "Only %N% files"\n'
            'set WARNINGS = "%WarningCount%"\nset ERRORS = "%ErrorCount%"\n')
    check('warning: success', (d['success'], d['exit']), (True, 0))
    check('warning: message', d['messages'], [{
        'kind': 'warning', 'text': 'Only 3 files', 'command': 'warning',
        'line': 6, 'file': os.path.join(WORK, 'warning', 'warning.ms')}])
    check('warning: counters', (d['errors'], d['warnings'], d['hints']),
          (0, 1, 0))
    check('warning: variables', d['results'], {'WARNINGS': '1', 'ERRORS': '0'})
    check('warning: console', 'Warning: Only 3 files' in d['log'], True)


def test_error():
    d = run('error', 'raise "Broken"\n  code: 7\n')
    check('error: failed', (d['success'], d['exit']), (False, 1))
    check('error: message', short(d, 'kind', 'text', 'line', 'handled'),
          [('error', 'Broken', 3, None)])

    d = run('handled',
            'try\n  raise "Broken"\nexcept\n  warning "Repaired"\nend\n'
            'batch "exit 3"\n  on-error: continue\n')
    check('handled: success', d['success'], True)
    check('handled: messages', short(d, 'kind', 'handled'),
          [('error', True), ('warning', None), ('error', True)])

    d = run('again', 'try\n  raise "Broken"\nexcept\n  raise\nend\n')
    check('raise again: only one message', short(d, 'text', 'handled'),
          [('Broken', None)])

    d = run('syntax', 'if "A" = "A"\n')
    check('syntax error', (d['success'], len(d['messages']) > 0),
          (False, True))


def test_warnings_are_errors():
    code = ('powershell """\n  \'{"kind":"warning","text":"Old file"}\' | '
            'Set-Content $env:MS_MESSAGES\n  """\n')
    d = run('strict0', code)
    check('without "warnings:"', (d['success'], d['warnings']), (True, 1))
    d = run('strict1', code + '  warnings: errors\n')
    check('"warnings: errors"', (d['success'], short(d, 'kind')),
          (False, [('warning',), ('error',)]))
    d = run('strict2', code + '  warnings: errors\n  on-error: continue\n')
    check('"warnings: errors" with on-error', d['success'], True)


def test_file():
    d = run('file', 'powershell """\n'
            '  $m = @(\n'
            '    @{ kind = "error"; text = "Wrong value"; code = "E12"; '
            'file = "data.csv"; line = 5 },\n'
            '    @{ kind = "hint"; text = "Größe" },\n'
            '    @{ text = "No kind" })\n'
            '  $m | ForEach-Object { $_ | ConvertTo-Json -Compress } | '
            'Set-Content -Encoding UTF8 $env:MS_MESSAGES\n'
            '  Add-Content $env:MS_MESSAGES "not json"\n'
            '  exit 4\n'
            '  """\n')
    check('MS_MESSAGES: messages', short(d, 'kind', 'text', 'code',
                                         'source_file', 'source_line')[:3],
          [('error', 'Wrong value', 'E12', 'data.csv', 5),
           ('hint', 'Größe', None, None, None),
           ('warning', 'No kind', None, None, None)])
    check('MS_MESSAGES: wrong line', len(d['messages']), 4)
    check('MS_MESSAGES: one error, the exit code is not a second one',
          (d['success'], d['errors'], d['error']['code']), (False, 1, 4))


LINES = [
    ('Unit1.pas(12) Error: E2003 Undeclared identifier',
     ('error', 'Undeclared identifier', 'E2003', 'Unit1.pas', 12)),
    ('Unit1.pas(13) Hinweis: H2164 Variable wird nicht benutzt',
     ('hint', 'Variable wird nicht benutzt', 'H2164', 'Unit1.pas', 13)),
    ('Fatal: F1026 File not found',
     ('error', 'File not found', 'F1026', None, None)),
    (r'C:\a b\x.cs(12,5): error CS1002: ; expected [C:\a\x.csproj]',
     ('error', r'; expected [C:\a\x.csproj]', 'CS1002', r'C:\a b\x.cs', 12)),
    ('a.rc(3) : fatal error RC1015: cannot open include file',
     ('error', 'cannot open include file', 'RC1015', 'a.rc', 3)),
    ('LINK : fatal error LNK1104: cannot open file',
     ('error', 'cannot open file', 'LNK1104', 'LINK', None)),
    (r'C:\src\main.c:7:12: warning: unused variable',
     ('warning', 'unused variable', None, r'C:\src\main.c', 7)),
    ('main.c:8: note: declared here',
     ('hint', 'declared here', None, 'main.c', 8)),
    (r'Error on line 4 in C:\s\x.iss: Unknown directive',
     ('error', 'Unknown directive', None, r'C:\s\x.iss', 4)),
    ('Error in script "x.nsi" on line 9 -- aborting creation process',
     ('error', 'Error in script "x.nsi" on line 9 -- aborting creation '
      'process', None, 'x.nsi', 9)),
    ('warning 6000: unknown variable',
     ('warning', 'unknown variable', '6000', None, None)),
    ('ERROR: Access is denied.',
     ('error', 'Access is denied.', None, None, None)),
]
NO_MESSAGES = [
    '0 Error(s)', '    0 Warning(s)', 'errors: 0', 'No errors found',
    'Compile error.log', '12:30:15 started', 'Error handling is on',
    'x.pas(120)', 'http://localhost:80: ready', '2 warnings generated.']


def test_output():
    folder = os.path.join(WORK, 'output')
    os.makedirs(folder)
    with open(os.path.join(folder, 'lines.txt'), 'w', encoding='utf-8') as f:
        f.write('\n'.join([l for l, _ in LINES] + NO_MESSAGES) + '\n')
    code = 'powershell "Get-Content $env:MS_FILE"\n' \
        '  inputs: ["FILE" -> "%SCRIPTDIR%\\lines.txt"]\n'
    d = run('output', code + '  find-messages: true\n')
    check('output: nothing fails', d['success'], True)
    found = short(d, 'kind', 'text', 'code', 'source_file', 'source_line')
    for line, expected in LINES:
        check('output: ' + line, expected in found, True)
        if expected not in found:
            print('        ', [f for f in found if f[1] in line])
    check('output: no other messages', len(found), len(LINES))
    os.makedirs(os.path.join(WORK, 'output0'))
    shutil.copy(os.path.join(folder, 'lines.txt'),
                os.path.join(WORK, 'output0'))
    d = run('output0', code)
    check('output: only if wanted', d['messages'], [])


def test_batch():
    d = run('batch', 'batch """\n  @echo off\n  echo a.c:3:1: error: broken\n'
            '  """\n  find-messages: true\n')
    check('batch: find-messages', short(d, 'text', 'source_line'),
          [('broken', 3)])
    folder = os.path.join(WORK, 'batchfile')
    os.makedirs(folder)
    with open(os.path.join(folder, 'x.bat'), 'w', newline='') as f:
        f.write('@echo a.c:4:1: warning: old\r\n')
    d = run('batchfile', 'batch-file "x.bat"\n  find-messages: true\n')
    check('batch-file: find-messages', short(d, 'text', 'source_line'),
          [('old', 4)])


def test_included():
    folder = os.path.join(WORK, 'included')
    os.makedirs(folder)
    with open(os.path.join(folder, 'part.ms'), 'w') as f:
        f.write('makestudio 5\n\nwarning "Inside"\nraise "Stop"\n')
    for command in ('include', 'run'):
        d = run('included', 'set A = "1"\n%s "part.ms"\n' % command)
        check(command + ': messages of the other script',
              [(k, t, l, os.path.basename(f)) for k, t, l, f in
               short(d, 'kind', 'text', 'line', 'file')],
              [('warning', 'Inside', 3, 'part.ms'),
               ('error', 'Stop', 4, 'part.ms')])


def test_variables():
    d = run('own', 'result A\nresult B\nset WarningCount = "x"\n'
            'batch "rem"\nset A = "%WarningCount%"\nwarning "w"\n'
            'set B = "%WarningCount%"\n')
    check('variable with the same name', d['results'], {'A': 'x', 'B': '1'})
    folder = os.path.join(WORK, 'called')
    os.makedirs(folder)
    with open(os.path.join(folder, 'part.ms'), 'w') as f:
        f.write('makestudio 5\n\nresult N\nwarning "2"\n'
                'set N = "%WarningCount%"\n')
    d = run('called', 'result N\nresult AFTER\nwarning "1"\nrun "part.ms"\n'
            '  results: ["N" -> "N"]\nset AFTER = "%WarningCount%"\n')
    check('variables of a script which was called', d['results'],
          {'N': '2', 'AFTER': '2'})
    d = run('handled2', 'run "x.ms"\n  on-error: continue\n')
    check('missing script', (d['success'], d['errors']), (True, 1))


def test_secret():
    ENV['MAKESTUDIO_SECRET_ZZ_TEST'] = 'geheim123'
    d = run('secret', 'secret PW from "zz-test"\nwarning "It is %PW%"\n')
    check('password is hidden', ('geheim123' in json.dumps(d), d['warnings']),
          (False, 1))


def test_many():
    d = run('many', 'powershell """\n  1..5000 | ForEach-Object { '
            '"a.c:${_}:1: note: hint $_" }\n  "a.c:1:1: error: last"\n'
            '  "a.c:1:1: error: last"\n  """\n  find-messages: true\n')
    check('many: counters', (d['errors'], d['hints']), (1, 5000))
    check('many: the error is described',
          (len(d['messages']), d['messages'][-1]['text']), (100, 'last'))


def test_handled_in_called_script():
    folder = os.path.join(WORK, 'parent')
    os.makedirs(folder)
    with open(os.path.join(folder, 'child.ms'), 'w') as f:
        f.write('makestudio 5\n\ntry\n  raise "caught"\nexcept\n'
                '  warning "w"\nend\n')
    d = run('parent', 'run "child.ms"\n  warnings: errors\n')
    found = [(m['kind'], m['text'], m.get('handled', False))
             for m in d['messages']]
    check('handled in the script which was called',
          (d['errors'], ('error', 'caught', True) in found,
           [m[2] for m in found if m[0] == 'error' and m[1] != 'caught']),
          (2, True, [False]))


def test_reported_but_successful():
    # the command reports an error and succeeds, what fails later is another one
    part = ('powershell """\n  Set-Content $env:MS_MESSAGES '
            '\'{"kind": "error", "text": "reported"}\'\n  """\n')
    d = run('missing', 'result R\n' + part)
    check('reported, then a result is missing',
          (d['success'], d['errors'], len(d['messages'])), (False, 2, 2))
    folder = os.path.join(WORK, 'badchild')
    os.makedirs(folder)
    with open(os.path.join(folder, 'child.ms'), 'w') as f:
        f.write('makestudio 5\n\ntry\n')
    d = run('badchild', part + 'run "child.ms"\n')
    check('reported, then a script with a wrong syntax',
          (d['success'], d['errors'], len(d['messages'])), (False, 2, 2))


def test_more_errors_than_stored():
    # every command reports one error and fails: it must be counted once
    fail = ('python """\n  import json, os, sys\n'
            '  with open(os.environ["MS_MESSAGES"], "w") as f:\n'
            '      for i in range(int(os.environ["MS_N"])):\n'
            '          print(json.dumps({"kind": "error", "text": '
            'os.environ["MS_T"] + str(i)}), file=f)\n'
            '  sys.exit(1)\n  """\n  inputs: ["N" -> "%s" "T" -> "%s"]\n')
    d = run('full', fail % (4000, 'a') + '  on-error: continue\n' +
            fail % (1, 'b') + '  on-error: continue\n' + fail % (1, 'last'))
    check('more errors than stored: counter', d['errors'], 4002)
    check('more errors than stored: the last one is in the list',
          [m['text'] for m in d['messages'] if not m.get('handled')],
          ['last0'])


def test_compilers():
    if glob.glob(r'C:\Program Files (x86)\Embarcadero\Studio\*\bin\dcc32.exe'):
        folder = os.path.join(WORK, 'delphi')
        os.makedirs(folder)
        with open(os.path.join(folder, 'x.dpr'), 'w', newline='') as f:
            f.write('program x;\r\n{$APPTYPE CONSOLE}\r\nvar I: Integer;\r\n'
                    'procedure P;\r\nvar J: Integer;\r\nbegin\r\nend;\r\n'
                    'begin\r\n  P;\r\n  Y := 1;\r\nend.\r\n')
        d = run('delphi', 'delphi.compile "x.dpr"\n')
        check('Delphi: messages', [m[:3] for m in short(
            d, 'kind', 'code', 'source_line') if m[0] != 'hint'
            or m[1] == 'H2164'],
            [('hint', 'H2164', 5), ('error', 'E2003', 10)])
        # folders which Delphi enters but does not install, for example lib\\de
        check('Delphi: no hint about missing folders',
              [m['text'] for m in d['messages'] if m.get('code') == 'H2675'
               and '\\lib\\' in m['text']], [])
        with open(os.path.join(folder, 'Größe.pas'), 'w', newline='',
                  encoding='utf-8-sig') as f:
            f.write('unit Größe;\r\ninterface\r\nprocedure P;\r\n'
                    'implementation\r\nprocedure P;\r\nvar K: Integer;\r\n'
                    'begin\r\n  if K > 0 then Halt;\r\nend;\r\nend.\r\n')
        u = run('delphi', 'delphi.compile "Größe.pas"\n')
        check('Delphi: umlauts', short(
            u, 'kind', 'code', 'source_file', 'source_line'),
            [('warning', 'W1036', 'Größe.pas', 8)])
        check('Delphi: umlauts in the log', 'Größe.pas(8)' in u['log'], True)
        check('Delphi: failed', (d['success'], d['error']['line']), (False, 3))


tests = [v for k, v in sorted(globals().items()) if k.startswith('test_')]
try:
    with concurrent.futures.ThreadPoolExecutor(4) as pool:
        for t, f in [(t, pool.submit(t)) for t in tests]:
            try:
                f.result()
            except Exception as e:
                failed += 1
                print('FAIL  %s: %r' % (t.__name__, e))
finally:
    shutil.rmtree(WORK, ignore_errors=True)
print('%d failed' % failed)
sys.exit(1 if failed else 0)
