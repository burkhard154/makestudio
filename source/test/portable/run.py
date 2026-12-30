"""Tests Make Studio from a stick (portable.txt, folder userdata).

    python run.py <folder with ms.exe>

Works with copies in the temporary folder. The real settings in the registry
are only read, to check that nothing changes there.
"""
import concurrent.futures
import ctypes
import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import threading
import time
import winreg

BIN = os.path.abspath(sys.argv[1])
WORK = tempfile.mkdtemp(prefix='makestudio-portable-')
PROFILE = os.path.join(WORK, 'profile')
os.makedirs(PROFILE)
ENV = dict(os.environ, APPDATA=PROFILE, LOCALAPPDATA=PROFILE)
ENV.pop('MAKESTUDIO_CATALOG', None)
failed = 0


def check(name, value, expected=True):
    global failed
    if value == expected:
        print('ok    ' + name)
    else:
        failed += 1
        print('FAIL  %s\n        expected %r\n        found    %r' %
              (name, expected, value))


def registry(key=r'Software\optimeas\makestudio'):
    """All values of Make Studio in the registry."""
    result = {}
    try:
        with winreg.OpenKey(winreg.HKEY_CURRENT_USER, key) as k:
            keys, values, _ = winreg.QueryInfoKey(k)
            for i in range(values):
                name, value, _ = winreg.EnumValue(k, i)
                result[key, name] = value
            for name in [winreg.EnumKey(k, i) for i in range(keys)]:
                result.update(registry(key + '\\' + name))
    except FileNotFoundError:
        pass
    return result


class Stick:
    def __init__(self, name, portable=True):
        self.folder = os.path.join(WORK, name)
        shutil.copytree(BIN, self.folder, ignore=shutil.ignore_patterns(
            'portable.txt', 'userdata', 'examples', 'help', '*test.exe'))
        if portable:
            with open(self.path('portable.txt'), 'w') as f:
                f.write('x')

    def path(self, *names):
        return os.path.join(self.folder, *names)

    def ms(self, *args, **env):
        r = subprocess.run([self.path('ms.exe'), *args], env=dict(ENV, **env),
                           stdin=subprocess.DEVNULL, capture_output=True,
                           cwd=self.folder, timeout=100)
        self.text = (r.stdout + r.stderr).decode('cp850', 'replace')
        return r.returncode

    def script(self, name, text, *args, **env):
        with open(self.path(name), 'w', encoding='utf-8') as f:
            f.write('makestudio 5\n\n' + text)
        return self.ms(self.path(name), '/unattended', *args, **env)

    def settings(self):
        with open(self.path('userdata', 'settings.json'), encoding='utf-8') as f:
            return json.load(f)


def write_catalog(folder):
    import hashlib
    import zipfile
    os.makedirs(folder)
    package = os.path.join(folder, 'hello-1.0.zip')
    with zipfile.ZipFile(package, 'w') as z:
        z.writestr('say.ms', 'makestudio 5\n\nresult R\nset R = "hello"\n')
        z.writestr('README.md', 'x')
    with open(package, 'rb') as f:
        sha = hashlib.sha256(f.read()).hexdigest()
    with open(os.path.join(folder, 'catalog.json'), 'w') as f:
        json.dump({'format': 1, 'extensions': [{
            'name': 'hello', 'version': '1.0', 'description': 'd',
            'author': 'a', 'license': 'MIT', 'commands': ['hello.say'],
            'package': 'hello-1.0.zip', 'sha256': sha}]}, f)


def main():
    before = registry()
    delphi = registry(r'Software\Embarcadero\BDS')
    s = Stick('stick \u00e4')
    catalog = os.path.join(WORK, 'catalog')
    for name in ['', 'x'] + [str(i) for i in range(18)]:
        write_catalog(catalog + name)

    # settings of the program and of a plugin
    check('catalog: saved', s.ms('/extension', 'catalog', catalog), 0)
    check('catalog: file', s.settings().get('general', {}).get('ExtensionCatalog', '').lower(),
          catalog.lower())
    data = s.settings()
    data['general']['Platform'] = 2
    data['Mine'] = {'text': 'a "b"\nc \u00e4'}
    with open(s.path('userdata', 'settings.json'), 'w', encoding='utf-8') as f:
        json.dump(data, f)
    check('plugin: runs', s.script('x.ms', 'set A = "1"\n'), 0)
    check('plugin: reads its number', re.findall('platform set to: (.*?)\r', s.text), ['Win64'] if delphi else [])
    # nothing is selected yet: the newest version, or none on this computer
    check('plugin: does not ask', 'Nobody is there' in s.text, False)
    check('other values stay', 'ExtensionCatalog' in s.settings()['general'])

    # extensions
    check('extension: installed', s.ms('/extension', 'install', 'hello'), 0)
    check('extension: folder', os.path.exists(
        s.path('userdata', 'extensions', 'hello', 'say.ms')))
    text = 'result X\nhello.say\n  result: X\nset X = "%PersonalApplicationFolder%|%ProgramApplicationFolder%"\n'
    out = os.path.join(WORK, 'out.json')
    check('extension: runs', s.script('h.ms', text, '/result', out), 0)
    with open(out, encoding='utf-8') as f:
        folders = json.load(f)['results']['X']
    check('folders', folders, s.path('userdata') + '\\|' +
          s.path('userdata', 'documents') + '\\')

    # the list of the AI services is encrypted for the user
    check('ai: added', s.ms('/ai', 'add', 'zz-portable', 'http://localhost:9/v1',
                            '/model', 'm'), 0)
    s.ms('/ai', 'list')
    check('ai: listed', 'zz-portable' in s.text)
    check('ai: other computer, no error', s.ms('/ai', 'list', COMPUTERNAME='OTHER'), 0)
    check('ai: other computer, empty', 'zz-portable' in s.text, False)

    # another drive or folder
    moved = os.path.join(WORK, 'moved')
    for _ in range(20):
        try:
            os.rename(s.folder, moved)
            break
        except PermissionError:
            time.sleep(0.5)
    s.folder = moved
    check('moved: runs', s.script('h.ms', text), 0)

    # several programs at the same time, no change is lost
    with concurrent.futures.ThreadPoolExecutor(6) as pool:
        def change(i):
            return s.ms('/extension', 'catalog', catalog + str(i))
        check('parallel: exit codes', set(pool.map(change, range(18))), {0})
    check('parallel: complete', 
          s.settings()['Mine'] == data['Mine'] and
          s.settings()['general']['Platform'] == 2)
    check('parallel: nothing is left', [f for f in os.listdir(
        s.path('userdata')) if f.startswith('settings.json.')], [])

    # another program changes the settings for a long time, a slow stick:
    # nothing is written without the lock
    s.ms('/extension', 'catalog', catalog)
    k = ctypes.windll.kernel32
    k.CreateMutexW.restype = ctypes.c_void_p
    lock = ctypes.c_void_p(k.CreateMutexW(None, True, 'MakeStudio-' + hashlib.sha256(
        s.path('userdata', 'settings.json').lower().encode()).hexdigest()[:32]))
    p = subprocess.Popen([s.path('ms.exe'), '/extension', 'catalog', catalog + '7'],
                         env=ENV, stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL)
    time.sleep(8)
    check('lock: waits', p.poll(), None)
    check('lock: nothing written', s.settings()['general']['ExtensionCatalog']
          .endswith('7'), False)
    k.ReleaseMutex(lock)
    check('lock: then saved', p.wait(20), 0)
    check('lock: written', s.settings()['general']['ExtensionCatalog'][-1], '7')
    k.CloseHandle(lock)

    # a virus scanner reads the file for a moment: it must not count as damaged
    name = s.path('userdata', 'settings.json')
    handle = ctypes.windll.kernel32.CreateFileW
    handle.restype = ctypes.c_void_p
    for access, title in ((0x80000000, 'reading'), (0xC0000000, 'locked')):
        h = handle(name, access, 1 if title == 'reading' else 0, None, 3, 0, None)
        timer = threading.Timer(0.8, lambda: ctypes.windll.kernel32.CloseHandle(
            ctypes.c_void_p(h)))
        timer.start()
        check(title + ': saved', s.ms('/extension', 'catalog', catalog + '3'), 0)
        timer.join()
        check(title + ': other values stay', 'Mine' in s.settings())
        check(title + ': not damaged', os.path.exists(name + '.damaged'), False)

    # damaged file: it is kept
    name = s.path('userdata', 'settings.json')
    with open(name, 'w') as f:
        f.write('{"": {broken')
    check('damaged: runs', s.script('h.ms', text), 0)
    check('damaged: saves', s.ms('/extension', 'catalog', catalog), 0)
    check('damaged: new file', 'ExtensionCatalog' in s.settings()['general'])
    with open(name + '.damaged') as f:
        check('damaged: old file', f.read(), '{"": {broken')

    # write-protected: scripts run, settings report an error
    os.chmod(name, stat.S_IREAD)
    check('protected: runs', s.script('x.ms', 'set A = "1"\n'), 0)
    check('protected: setting', s.ms('/extension', 'catalog', catalog + 'x') != 0)
    check('protected: message', 'settings.json' in s.text)
    os.chmod(name, stat.S_IWRITE)

    found = [os.path.join(f, n)[len(PROFILE):] for f, _, names in os.walk(PROFILE)
             for n in names]
    check('nothing in the profile', found, [])
    check('nothing in the registry', registry() == before)

    # without portable.txt nothing is stored beside the program
    n = Stick('installed', portable=False)
    check('installed: runs', n.script('x.ms', 'set A = "1"\n'), 0)
    check('installed: ai', n.ms('/ai', 'add', 'zz-portable', 'http://localhost:9/v1',
                                '/model', 'm'), 0)
    check('installed: no userdata', os.path.exists(n.path('userdata')), False)
    check('installed: profile', os.path.exists(
        os.path.join(PROFILE, 'MakeStudio', 'ai-services.dat')))


try:
    main()
finally:
    shutil.rmtree(WORK, ignore_errors=True)
print('%d failed' % failed)
sys.exit(1 if failed else 0)
