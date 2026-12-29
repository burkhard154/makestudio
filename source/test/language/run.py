"""Tests of the translated user interface.

    python source/test/language/run.py <folder>

The folder contains makestudio.exe, the plugins and languagetest.exe. For every
language in bin/locale:
- all texts are translated and the placeholders are correct (localize/texts.py)
- all forms can be created; nothing is cut off or overlaps, and no access key is
  used twice, if this is not so in English too
- scripts are saved exactly as in English
"""
import filecmp
import glob
import os
import shutil
import subprocess
import sys
import tempfile
import winreg
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, '..', '..', '..'))
TEST_KEY = r'Software\makestudio-languagetest'
failed = []


def check(ok, text):
    if not ok:
        failed.append(text)
        print('FAILED ', text)


def run(program, language, data, *args):
    env = dict(os.environ, MAKESTUDIO_LANGUAGE=language, APPDATA=data, LOCALAPPDATA=data)
    r = subprocess.run([program, *args], env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=100)
    text = r.stdout.decode('utf-8', 'replace').splitlines()
    check(r.returncode == 0, f'{language}: {args[0]}: exit code {r.returncode} {text[-1:]}')
    check(text[:1] == [f'language\t{language}'], f'{language}: {args[0]}: {text[:1]}')
    return [line for line in text[1:]]


def delete_key(name):
    try:
        with winreg.OpenKey(winreg.HKEY_CURRENT_USER, name, 0, winreg.KEY_ALL_ACCESS) as key:
            while winreg.QueryInfoKey(key)[0]:
                delete_key(name + '\\' + winreg.EnumKey(key, 0))
        winreg.DeleteKey(winreg.HKEY_CURRENT_USER, name)
    except FileNotFoundError:
        pass


def main():
    folder = os.path.abspath(sys.argv[1])
    r = subprocess.run([sys.executable, os.path.join(ROOT, 'localize', 'texts.py'), '--check'])
    check(r.returncode == 0, 'texts.py --check')
    locale = os.path.join(ROOT, 'bin', 'locale')
    languages = sorted(os.listdir(locale))
    with tempfile.TemporaryDirectory() as temp:
        # the forms are shown without plugins
        alone = os.path.join(temp, 'alone')
        os.makedirs(alone)
        shutil.copy(os.path.join(folder, 'languagetest.exe'), alone)
        shutil.copytree(os.path.join(folder, 'Help'), os.path.join(alone, 'Help'))
        for target in alone, folder:
            shutil.copytree(locale, os.path.join(target, 'locale'), dirs_exist_ok=True)
        scripts = [name for pattern in ('source/examples/**/*.ms', 'source/test/**/*.jmk', 'setup/*.jmk')
                   for name in glob.glob(os.path.join(ROOT, pattern), recursive=True)]
        names = os.path.join(temp, 'scripts.txt')
        with open(names, 'w', encoding='utf-8') as f:
            f.write('\n'.join(scripts))

        def work(job):
            language, kind = job
            target = os.path.join(temp, kind + '-' + language)
            data = os.path.join(temp, 'data-' + kind + '-' + language)
            os.makedirs(target)
            os.makedirs(data)
            if kind == 'forms':
                return run(os.path.join(alone, 'languagetest.exe'), language, data, kind, target)
            return run(os.path.join(folder, 'languagetest.exe'), language, data, kind, names, target)

        jobs = [(language, kind) for language in ['en'] + languages for kind in ('forms', 'scripts')]
        with ThreadPoolExecutor(4) as pool:
            results = dict(zip(jobs, pool.map(work, jobs)))
        # the forms of two languages use it at the same time
        delete_key(TEST_KEY)

        for language in languages:
            known = results['en', 'forms']
            for line in results[language, 'forms']:
                if not line.startswith(('menu\t', 'form\t')):
                    check(line in known, f'{language}: {line}')
            check(len([s for s in results[language, 'forms'] if s.startswith('form\t')]) ==
                  len([s for s in known if s.startswith('form\t')]), f'{language}: number of forms')
            a, b = (os.path.join(temp, 'scripts-' + s) for s in ('en', language))
            files = sorted(set(os.listdir(a)) | set(os.listdir(b)))
            check('new.ms' in files and len(files) > 20, f'{language}: {len(files)} scripts')
            _, different, errors = filecmp.cmpfiles(a, b, files, shallow=False)
            for name in different + errors:
                check(False, f'{language}: script {name} is different')
            print(f'{language}: {len(files)} scripts compared')
    print(len(failed), 'failed')
    sys.exit(1 if failed else 0)


if __name__ == '__main__':
    main()
