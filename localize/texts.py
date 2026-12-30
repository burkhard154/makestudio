"""Texts of the user interface: collects them, updates the PO files, writes the MO files.

    python localize/texts.py            updates localize/<language>.po and writes
                                        res/locale/<language>/LC_MESSAGES/makestudio.mo
    python localize/texts.py --check    changes nothing, fails if something is missing
    python localize/texts.py --new fr   starts a language

The English text is the key. README.md describes the rules.
"""
import glob
import os
import re
import struct
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
SOURCE = os.path.join(ROOT, 'source')

# only used by ms.exe and the scheduled runs, which stay English
ENGLISH_UNITS = {'ms.dpr'}
# descriptions of the commands of Make Studio itself, in the format of *.commands
DESCRIPTIONS = {'framework/msCommandHelp.pas', 'framework/msScriptFormat.pas'}
# published properties with texts for the user
PROPERTIES = {'caption', 'hint', 'text', 'title', 'filter', 'texthint', 'statustext',
              'items.strings', 'lines.strings', 'editlabel.caption', 'tabs.strings'}
ESCAPES = {'n': '\n', 'r': '\r', 't': '\t', '"': '"', '\\': '\\'}


def read_source(name):
    with open(name, 'rb') as f:
        data = f.read()
    if data.startswith(b'\xef\xbb\xbf'):
        return data.decode('utf-8-sig')
    return data.decode('cp1252', 'replace')


def tokens(text):
    """Strings as ('s', value), everything else as ('w', word). No comments."""
    i, n, result = 0, len(text), []
    while i < n:
        c = text[i]
        if c.isspace():
            i += 1
        elif text.startswith('//', i):
            j = text.find('\n', i)
            i = n if j < 0 else j
        elif c == '{':
            j = text.find('}', i)
            i = n if j < 0 else j + 1
        elif text.startswith('(*', i):
            j = text.find('*)', i)
            i = n if j < 0 else j + 2
        elif c == "'" or (c == '#' and re.match(r'#(\$[0-9a-fA-F]|\d)', text[i:i + 3])):
            value = ''
            while i < n and text[i] in "'#":
                m = re.compile(r"'((?:[^'\n]|'')*)'|#(\$[0-9a-fA-F]+|\d+)").match(text, i)
                if not m:
                    i += 1
                    break
                if m[2]:
                    value += chr(int(m[2][1:], 16) if m[2][0] == '$' else int(m[2]))
                else:
                    value += m[1].replace("''", "'")
                i = m.end()
            result.append(('s', value))
        else:
            m = re.compile(r'[A-Za-z_][\w.]*|.', re.S).match(text, i)
            result.append(('w', m[0]))
            i = m.end()
    return result


def resource_strings(text):
    t = tokens(text) + [('w', '')] * 3
    i = 0
    while t[i][1] or t[i][0] == 's':
        if t[i][0] == 'w' and t[i][1].lower() == 'resourcestring':
            i += 1
            while t[i][0] == 'w' and t[i + 1] == ('w', '='):
                name, value = t[i][1], ''
                i += 2
                while t[i] != ('w', ';'):
                    if t[i][0] == 's':
                        value += t[i][1]
                    elif t[i][1].lower() == 'slinebreak':
                        value += '\r\n'
                    elif t[i][1] != '+':
                        raise ValueError(f'{name}: unknown constant {t[i][1]}')
                    i += 1
                i += 1
                yield name, value
        else:
            i += 1


def registered_names(text):
    """The names and hints of commands which a plugin registers, and captions,
    if they are not resource strings"""
    t = tokens(text) + [('w', '')] * 3
    for i, (kind, word) in enumerate(t):
        if kind == 'w' and word.lower().endswith('.addcommandtype'):
            while t[i] not in (('w', ';'), ('w', '')):
                i += 1
                if t[i][0] == 's' and ' ' in t[i][1]:
                    yield 'AddCommandType', t[i][1]
        elif kind == 'w' and word == 'FCaption' and t[i + 1:i + 3] == [('w', ':'), ('w', '=')] \
                and t[i + 3][0] == 's' and t[i + 4] == ('w', ';'):
            yield 'FCaption', t[i + 3][1]
        elif kind == 's' and word.lower().startswith(('extra\\', '&extra\\')):
            for part in word.split('\\'):  # the path of a menu item
                yield 'menu', part


def form_texts(text):
    """The texts of a .dfm in the text format."""
    objects, t, i = [], tokens(text) + [('w', '')] * 4, 0
    while t[i][1] or t[i][0] == 's':
        kind, word = t[i]
        if kind == 'w' and word in ('object', 'inherited', 'inline'):
            objects.append(t[i + 1][1])
            i += 2
        elif kind == 'w' and word == 'end':
            if objects:
                objects.pop()
            i += 1
        elif kind == 'w' and t[i + 1] == ('w', '=') and t[i + 2][0] in 'sw':
            i += 2
            if t[i] == ('w', '<'):  # a collection: its items end with "end" too
                i += 1
                continue
            is_list = t[i] == ('w', '(')
            i += is_list
            values = []
            while t[i][0] == 's' or t[i] == ('w', '+'):
                if t[i][0] == 's':
                    if values and t[i - 1] == ('w', '+'):
                        values[-1] += t[i][1]
                    else:
                        values.append(t[i][1])
                i += 1
            if values and word.lower() in PROPERTIES:
                value = '\r\n'.join(values) + ('\r\n' if is_list else '')
                if is_list and word.lower() == 'lines.strings' or not is_list:
                    values = [value]
                for value in values:
                    if value.strip() != (objects[-1] if objects else ''):
                        yield (objects[-1] if objects else '') + '.' + word, value
        elif kind == 'w' and word == 'item':
            objects.append(objects[-1] if objects else '')
            i += 1
        else:
            i += 1


def description_texts(lines):
    """Explanations in the files *.commands of the plugins, shown in the help"""
    for line in lines:
        m = re.match(r'((?:help|result)(?:\.[\w-]+)?)=(.*)', line.strip())
        if m:
            yield m[1], m[2].strip()


def is_text(value):
    """At least one word, no placeholder for the code"""
    plain = re.sub(r'%(\d+:)?-?\d*(\.\d+)?[a-zA-Z]|&', '', value)
    return bool(re.search(r'[A-Za-z]{2}', plain))


def collect():
    """{text: [places]}, line breaks as \\n"""
    result = {}

    def add(value, place):
        value = value.replace('\r\n', '\n').replace('\n\r', '\n').replace('\r', '\n')
        if is_text(value):
            result.setdefault(value, []).append(place)

    with open(os.path.join(HERE, 'sources.txt'), encoding='utf-8') as f:
        patterns = [s.strip() for s in f if s.strip() and not s.startswith('#')]
    files, skipped = set(), set()
    for p in patterns:
        names = glob.glob(os.path.join(SOURCE, p.lstrip('!')))
        if not names:
            raise ValueError(f'sources.txt: no file for {p}')
        (skipped if p.startswith('!') else files).update(os.path.normpath(n) for n in names)
    for name in sorted(files - skipped):
        place = os.path.relpath(name, SOURCE).replace('\\', '/')
        text = read_source(name)
        if name.lower().endswith('.commands'):
            values = description_texts(text.splitlines())
        elif name.lower().endswith('.dfm'):
            if not text.lstrip().startswith(('object', 'inherited')):
                raise ValueError(f'{place} is not in the text format')
            values = form_texts(text)
        else:
            values = [*resource_strings(text), *registered_names(text)]
            if place in DESCRIPTIONS:
                text = ''.join(v for kind, v in tokens(text) if kind == 's')
                values += description_texts(text.split('\n'))
        for key, value in values:
            # name, author and description of a plugin are shown in English
            if key.startswith('struPlugin'):
                continue
            add(value, f'{place}: {key}')
    with open(os.path.join(HERE, 'same.txt'), encoding='utf-8') as f:
        for line in f:
            result.pop(line.rstrip('\r\n'), None)
    with open(os.path.join(HERE, 'library.txt'), encoding='utf-8') as f:
        for line in f:
            if line.strip() and not line.startswith('#'):
                add(line.rstrip('\r\n').replace('\\n', '\n'), 'library.txt')
    return result


def unquote(text):
    parts = re.findall(r'"((?:[^"\\]|\\.)*)"', text)
    return re.sub(r'\\(.)', lambda m: ESCAPES.get(m[1], m[0]), ''.join(parts))


def quote(text):
    text = text.replace('\\', '\\\\').replace('"', '\\"').replace('\t', '\\t')
    lines = text.split('\n')
    if len(lines) == 1:
        return f'"{text}"'
    lines = [s + '\\n' for s in lines[:-1]] + ([lines[-1]] if lines[-1] else [])
    return '""\n' + '\n'.join(f'"{s}"' for s in lines)


def read_po(name):
    """(header, {text: translation})"""
    if not os.path.exists(name):
        return '', {}
    with open(name, encoding='utf-8-sig') as f:
        text = f.read()
    result = {}
    for m in re.finditer(r'^msgid (.*\n(?:".*\n)*)msgstr (.*(?:\n".*)*)', text, re.M):
        key = unquote(m[1])
        if key in result:
            raise ValueError(f'{name}: twice: {key!r}')
        result[key] = unquote(m[2])
    return result.pop('', ''), result


def write_po(name, header, texts, places):
    parts = ['msgid ""\nmsgstr ' + quote(header)]
    for key in sorted(texts, key=lambda s: (s.lower(), s)):
        files = sorted({p.split(':')[0] for p in places.get(key, [])})
        parts.append(''.join(f'#: {f}\n' for f in files) +
                     f'msgid {quote(key)}\nmsgstr {quote(texts[key])}')
    with open(name, 'w', encoding='utf-8', newline='\n') as f:
        f.write('\n\n'.join(parts) + '\n')


def mo_data(items):
    keys = sorted(items, key=lambda s: s.encode('utf-8'))
    ids, texts, a, b = [], [], b'', b''
    for key in keys:
        k, v = key.encode('utf-8'), items[key].encode('utf-8')
        ids.append((len(k), len(a)))
        texts.append((len(v), len(b)))
        a += k + b'\0'
        b += v + b'\0'
    start = 28 + 16 * len(keys)
    return b''.join(
        [struct.pack('<7I', 0x950412DE, 0, len(keys), 28, 28 + 8 * len(keys), 0, 0)] +
        [struct.pack('<2I', n, start + p) for n, p in ids] +
        [struct.pack('<2I', n, start + len(a) + p) for n, p in texts] + [a, b])


def placeholders(text):
    """Which argument is shown in which format. "%s" after "%1:s" is argument 2"""
    found, following = [], 0
    for m in re.finditer(r'%(?:(\d+):)?(-?\d*(?:\.\d+)?[a-zA-Z])|%%', text):
        if m[2]:
            number = int(m[1]) if m[1] else following
            following = number + 1
            found.append((number, m[2].lower()))
        else:
            found.append((-1, '%'))
    return sorted(found)


def problems(key, value):
    if placeholders(key) != placeholders(value):
        yield 'placeholders'
    if key.count('|') != value.count('|'):
        yield 'parts of the filter'
    if '|' not in key and key.count('&') == 1 and '& ' not in key and value.count('&') > 1:
        yield 'more than one access key'
    if key[:1].isspace() != value[:1].isspace() or key[-1:].isspace() != value[-1:].isspace():
        yield 'space at the beginning or end'
    if key.endswith('...') != value.endswith('...'):
        yield '...'


def header_for(language):
    return ('Project-Id-Version: Make Studio\nMIME-Version: 1.0\n'
            'Content-Type: text/plain; charset=UTF-8\n'
            f'Content-Transfer-Encoding: 8bit\nLanguage: {language}\n')


def main():
    check = '--check' in sys.argv
    places = collect()
    errors = 0
    names = glob.glob(os.path.join(HERE, '*.po'))
    if '--new' in sys.argv:
        names = [os.path.join(HERE, sys.argv[sys.argv.index('--new') + 1] + '.po')]
    for name in sorted(names):
        language = os.path.splitext(os.path.basename(name))[0]
        _, known = read_po(name)
        header = header_for(language)
        texts = {key: known.get(key, '') for key in places}
        for key in sorted(set(known) - set(places)):
            print(f'{language}: not used any more: {key!r}')
            errors += check
        missing = sorted(key for key in texts if not texts[key])
        for key in missing:
            print(f'{language}: missing: {key!r}  ({places[key][0]})')
        errors += len(missing) if check else 0
        done = {}
        for key, value in texts.items():
            wrong = list(problems(key, value)) if value else []
            for text in wrong:
                print(f'{language}: {text}: {key!r} -> {value!r}')
            errors += len(wrong)
            # a wrong translation is not used, the English text is shown
            if value and not wrong:
                done[key] = value
        done[''] = header
        mo = os.path.join(ROOT, 'res', 'locale', language, 'LC_MESSAGES', 'makestudio.mo')
        data = mo_data(done)
        if check:
            with open(mo, 'rb') as f:
                if f.read() != data:
                    print(f'{language}: makestudio.mo is not up to date')
                    errors += 1
        else:
            write_po(name, header, texts, places)
            os.makedirs(os.path.dirname(mo), exist_ok=True)
            with open(mo, 'wb') as f:
                f.write(data)
        print(f'{language}: {len(texts)} texts, {len(missing)} missing')
    sys.exit(1 if errors else 0)


if __name__ == '__main__':
    main()
