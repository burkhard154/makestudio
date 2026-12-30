"""Checks the sources of the help.

    python source/test/help/check_pages.py

- every page exists in English and in German, with the same places
- all links lead to a page and to a place in it
- pictures exist, and all tags are closed
"""
import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parents[3]
LANGUAGES = ('en', 'de')
# pages which Make Studio creates itself
CREATED = {'plugins', 'extensions', 'makestudio/scripts'}
TAGS = 'table tr td th p ul ol li h1 h2 h3 pre code b title head body html'.split()


def folders():
    """The folders with the pages, and the names of the topics"""
    yield 'makestudio/', ROOT / 'res' / 'help'
    # the names in the program folder
    text = (ROOT / 'setup' / 'assemble.cmd').read_text(encoding='utf-8')
    for source, name in re.findall(r'^call :plugin (\w+) (\w+)', text, re.M):
        yield 'plugins/' + name, ROOT / 'source' / 'plugins' / source / 'help'
    for folder in sorted((ROOT / 'source' / 'extensions').iterdir()):
        if folder.is_dir():
            yield 'extensions/' + folder.name, folder / 'help'


def main():
    pages, errors = {}, []
    for topic, folder in folders():
        for language in LANGUAGES:
            files = list((folder / language).glob('*.html'))
            if not files:
                errors.append(f'{folder}: no pages in "{language}"')
            for file in files:
                if topic == 'makestudio/':
                    name = topic + file.stem
                else:
                    name = topic if file.stem == 'index' else topic + '/' + file.stem
                pages[language, name] = (file, file.read_text(encoding='utf-8'))

    for (language, name), (file, text) in pages.items():
        def error(message):
            errors.append(f'{file.relative_to(ROOT)}: {message}')

        other = pages.get(('de' if language == 'en' else 'en', name))
        if not other:
            error('missing in the other language')
        elif set(re.findall(r'\sid="([^"]+)"', text)) != set(re.findall(r'\sid="([^"]+)"', other[1])):
            error('other places than in the other language')
        for tag in TAGS:
            if len(re.findall(f'<{tag}[ >]', text)) != text.count(f'</{tag}>'):
                error(f'<{tag}> is not closed')
        for picture in re.findall(r'<img src="([^"]+)"', text):
            if not (file.parent / picture).is_file():
                error(f'no picture {picture}')
        parent = 'makestudio' if name.startswith('makestudio/') else '/'.join(name.split('/')[:2])
        for link in re.findall(r'href="([^"]+)"', text):
            if link.startswith('https:'):
                continue
            target, _, place = link.partition('#')
            if target.startswith('help:'):
                target = target[5:]
            elif not target:
                target = name
            elif target == 'index.html' and parent != 'makestudio':
                target = parent
            else:
                target = parent + '/' + target.removesuffix('.html')
            if target in CREATED:
                continue
            if (language, target) not in pages:
                error(f'link {link}: no page')
            elif place and f' id="{place}"' not in pages[language, target][1]:
                error(f'link {link}: no place')

    for text in errors:
        print('FAILED ', text)
    print(f'{len(pages)} pages, {len(errors)} failed')
    return 1 if errors else 0


if __name__ == '__main__':
    sys.exit(main())
