"""Tests of the help in the browser.

    python source/test/help/run.py <folder>

The folder contains the program folder of Make Studio and languagetest.exe. The
help is created in English and in German and is tested in Microsoft Edge without
a window (viewertest.js). check_pages.py checks the sources of the pages.
"""
import html
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

import check_pages

HERE = pathlib.Path(__file__).resolve().parent
EDGE = pathlib.Path(os.environ['ProgramFiles(x86)']) / 'Microsoft/Edge/Application/msedge.exe'
PAGE = '''<html><head><title>Help of zz</title></head><body><h1>Own page</h1>
<script>window.hacked = 1</script><img src="x" onerror="window.hacked = 1"><iframe src="a"></iframe>
<form></form><a id="bad" href="javascript:window.hacked=1">bad</a>
<p><a href="second.html">second</a> <a href="help:makestudio/variables#json">json</a></p></body></html>'''


def test(program, language, work):
    data = work / f'{language} ä'  # the path needs an encoding in the address
    extension = data / 'MakeStudio' / 'extensions' / 'zz-help'
    (extension / 'help' / 'en').mkdir(parents=True)
    # "onerror" loads nothing: the picture does not exist, so it is not part of the check
    (extension / 'help/en/index.html').write_text(PAGE.replace('<img src="x" onerror="window.hacked = 1">', ''),
                                                  encoding='utf-8')
    (extension / 'help/en/second.html').write_text(
        '<title>Second</title><body><h1>Second</h1>More pages</body>', encoding='utf-8')
    (extension / 'hello.ms').write_text('makestudio 5\ndescription "Says <b>hello</b>"\n', encoding='utf-8')
    env = dict(os.environ, MAKESTUDIO_LANGUAGE=language, APPDATA=str(data), LOCALAPPDATA=str(data))
    r = subprocess.run([program, 'help', 'command:JVCSUTILS.batchinternal'], env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=60)
    text = r.stdout.decode('utf-8', 'replace').splitlines()
    if r.returncode or text[:1] != [f'language\t{language}']:
        return [f'exit code {r.returncode}: {text}']
    index = pathlib.Path(text[-1])
    shutil.copy(HERE / 'viewertest.js', index.parent)
    page = index.read_text(encoding='utf-8')
    errors = []
    if f'<html lang="{language}">' not in page:
        errors.append('language of the page')
    index.write_text(page.replace('</body>', '<script src="viewertest.js"></script></body>'), encoding='utf-8')
    r = subprocess.run([EDGE, '--headless', '--disable-gpu', '--no-first-run', f'--user-data-dir={work / language}',
                        '--virtual-time-budget=60000', '--dump-dom', index.as_uri()],
                       stdin=subprocess.DEVNULL, capture_output=True, timeout=100)
    m = re.search(r'<pre id="test-result">(.*?)</pre>', r.stdout.decode('utf-8', 'replace'), re.S)
    if not m:
        return errors + ['the test did not run to the end']
    lines = html.unescape(m[1]).strip().split('\n')
    return errors + lines[1:]


def main():
    program = pathlib.Path(sys.argv[1]).resolve() / 'languagetest.exe'
    failed = check_pages.main()
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as work:
        with ThreadPoolExecutor() as pool:
            jobs = {x: pool.submit(test, program, x, pathlib.Path(work)) for x in ('en', 'de')}
            for language, job in jobs.items():
                for text in job.result():
                    print(f'FAILED  {language}: {text}')
                    failed += 1
    print(f'{failed} failed')
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
