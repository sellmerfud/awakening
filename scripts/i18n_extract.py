#!/usr/bin/env python3
"""
Extract the translatable messages from the Scala sources and update the
translation files in src/main/resources/i18n.

A translatable message is either a  tr"..."  interpolated string, a
tr("...")  call with a plain string literal, or a  N_("...")  call (text
marked for translation that is translated later with tr()).  The singular and plural form
of the nouns passed as string literals to the helper functions that
build counted phrases (amountOf, pluralize, numItem, askMapItems) and the
names of the piece types are also extracted, since pluralize() translates
them with I18n.trPlural().  The key of an interpolated
string is formed the same way as I18n.interpolate() does at run time:
each interpolated value is replaced with {0}, {1}, ...

Usage:
    scripts/i18n_extract.py            # update every .po file
    scripts/i18n_extract.py it         # update only it.po
    scripts/i18n_extract.py --check    # report missing translations, change nothing
    scripts/i18n_extract.py --keep     # keep messages no longer found in the source

Existing translations are kept.  New messages are added with an empty
msgstr (displayed in English until translated).  Messages that no longer
appear in the source are removed (unless --keep is given).
"""

import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SRC_DIR = os.path.join(ROOT, "src", "main", "scala")
I18N_DIR = os.path.join(ROOT, "src", "main", "resources", "i18n")

TR_START = re.compile(r'(?<![A-Za-z0-9_$])(?:tr|N_)(\(?)"')
IDENT = re.compile(r'[A-Za-z_][A-Za-z0-9_]*')
# Functions taking a noun to be pluralized: name -> index of the noun argument.
# The argument after the noun may be Some("plural form").
NOUN_FUNCS = {'amountOf': 1, 'pluralize': 1, 'numItem': 1, 'askMapItems': 2}
NOUN_START = re.compile(r'(?<![A-Za-z0-9_$.])(' + '|'.join(NOUN_FUNCS) + r')\(')
PIECE_TYPE = re.compile(r'extends PieceType\("([^"]+)"\)')
STRING_ARG = re.compile(r'\s*"((?:[^"\\]|\\.)*)"\s*$')
SOME_ARG = re.compile(r'\s*Some\(\s*"((?:[^"\\]|\\.)*)"\s*\)\s*$')

ESCAPES = {'n': '\n', 't': '\t', 'r': '\r', 'b': '\b', 'f': '\f',
           '"': '"', "'": "'", '\\': '\\'}


class ParseError(Exception):
    pass


def skip_string(src, i):
    """i points just after the opening quote of a (possibly interpolated)
    single-line string.  Returns the index just after the closing quote."""
    while i < len(src):
        c = src[i]
        if c == '\\':
            i += 2
        elif c == '"':
            return i + 1
        elif c == '$' and src.startswith('${', i):
            i = skip_braces(src, i + 2)
        elif c == '\n':
            raise ParseError("unterminated string")
        else:
            i += 1
    raise ParseError("unterminated string")


def skip_braces(src, i):
    """i points just after an opening brace.  Returns the index just after
    the matching closing brace, skipping nested strings and braces."""
    depth = 1
    while i < len(src):
        c = src[i]
        if c == '"':
            if src.startswith('"""', i):
                end = src.find('"""', i + 3)
                if end < 0:
                    raise ParseError("unterminated triple quoted string")
                i = end + 3
            else:
                i = skip_string(src, i + 1)
        elif c == "'" and i + 2 < len(src) and src[i + 2] == "'":
            i += 3
        elif c == "'" and src.startswith("'\\", i):
            i = src.find("'", i + 2) + 1
        elif c == '{':
            depth += 1
            i += 1
        elif c == '}':
            depth -= 1
            i += 1
            if depth == 0:
                return i
        else:
            i += 1
    raise ParseError("unbalanced braces")


def parse_message(src, i, interpolated, triple=False):
    """i points just after the opening quote(s).  Returns (key, end_index)."""
    key = []
    n = 0
    while i < len(src):
        c = src[i]
        if triple and src.startswith('"""', i) and not src.startswith('""""', i):
            return ''.join(key), i + 3
        if triple and c in '"\n':
            key.append(c)
            i += 1
        elif c == '\\':
            nxt = src[i + 1]
            if nxt == 'u':
                key.append(chr(int(src[i + 2:i + 6], 16)))
                i += 6
            else:
                key.append(ESCAPES.get(nxt, '\\' + nxt))
                i += 2
        elif c == '"':
            return ''.join(key), i + 1
        elif c == '\n':
            raise ParseError("unterminated string")
        elif interpolated and c == '$':
            if src.startswith('$$', i):
                key.append('$')
                i += 2
            elif src.startswith('${', i):
                i = skip_braces(src, i + 2)
                key.append('{%d}' % n)
                n += 1
            else:
                m = IDENT.match(src, i + 1)
                if not m:
                    raise ParseError("invalid $ in interpolated string")
                key.append('{%d}' % n)
                n += 1
                i = m.end()
        else:
            key.append(c)
            i += 1
    raise ParseError("unterminated string")


def split_args(src, i):
    """i points just after an opening parenthesis.  Returns the list of the
    top level arguments (as source text) up to the matching parenthesis."""
    args = []
    start = i
    depth = 0
    while i < len(src):
        c = src[i]
        if c == '"':
            if src.startswith('"""', i):
                i = src.find('"""', i + 3) + 3
            else:
                i = skip_string(src, i + 1)
            continue
        if c in '([{':
            depth += 1
        elif c in ')]}':
            if depth == 0:
                args.append(src[start:i])
                return args
            depth -= 1
        elif c == ',' and depth == 0:
            args.append(src[start:i])
            start = i + 1
        i += 1
    raise ParseError("unbalanced parentheses")


def unescape_literal(s):
    return re.sub(r'\\(.)', lambda m: ESCAPES.get(m.group(1), '\\' + m.group(1)), s)


def extract_nouns(src, rel):
    """Returns the (key, ref) pairs for the nouns passed to pluralizing functions."""
    nouns = []
    for m in NOUN_START.finditer(src):
        line_start = src.rfind('\n', 0, m.start()) + 1
        if '//' in src[line_start:m.start()] or re.match(r'\s*def\b', src[line_start:m.start()] + ' ') \
                or src[line_start:m.start()].strip().startswith('def'):
            continue
        try:
            args = split_args(src, m.end())
        except ParseError:
            continue
        index = NOUN_FUNCS[m.group(1)]
        if len(args) <= index:
            continue
        noun = STRING_ARG.match(args[index])
        if not noun:
            continue
        singular = unescape_literal(noun.group(1))
        plural = singular + 's'
        if len(args) > index + 1:
            given = SOME_ARG.match(args[index + 1])
            if given:
                plural = unescape_literal(given.group(1))
        nouns.append((singular, rel))
        nouns.append((plural, rel))
    for m in PIECE_TYPE.finditer(src):
        nouns.append((m.group(1), rel))
        nouns.append((m.group(1) + 's', rel))
    return nouns


def extract_file(path):
    with open(path, encoding='utf-8') as f:
        src = f.read()
    rel = os.path.relpath(path, ROOT)
    messages = []
    for m in TR_START.finditer(src):
        # Ignore matches inside line comments
        line_start = src.rfind('\n', 0, m.start()) + 1
        if '//' in src[line_start:m.start()]:
            continue
        lineno = src.count('\n', 0, m.start()) + 1
        interpolated = m.group(1) == ''
        triple = src.startswith('""', m.end())
        start = m.end() + 2 if triple else m.end()
        try:
            key, end = parse_message(src, start, interpolated, triple)
        except ParseError as e:
            sys.exit("%s:%d: %s" % (rel, lineno, e))
        if not interpolated and not src.startswith(')', end):
            sys.exit('%s:%d: tr("...") and N_("...") must be called with a single string literal' % (rel, lineno))
        # Ignore keys that are only placeholders and punctuation
        if re.search(r'[A-Za-z]', re.sub(r'\{\d+\}', '', key)):
            messages.append((key, rel))
    messages.extend(extract_nouns(src, rel))
    return messages


def extract_all():
    """Returns an ordered dict of key -> list of source references."""
    result = {}
    files = []
    for dirpath, _, filenames in os.walk(SRC_DIR):
        files.extend(os.path.join(dirpath, f) for f in filenames if f.endswith('.scala'))
    for path in sorted(files):
        for key, ref in extract_file(path):
            refs = result.setdefault(key, [])
            if ref not in refs:
                refs.append(ref)
    return result


def po_unescape(s):
    out = []
    i = 0
    while i < len(s):
        if s[i] == '\\' and i + 1 < len(s):
            out.append({'n': '\n', 't': '\t', '"': '"', '\\': '\\'}.get(s[i + 1], '\\' + s[i + 1]))
            i += 2
        else:
            out.append(s[i])
            i += 1
    return ''.join(out)


def po_escape(s):
    return s.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n').replace('\t', '\\t')


def read_po(path):
    """Returns (header_lines, {msgid: msgstr})."""
    header = []
    entries = {}
    if not os.path.exists(path):
        return header, entries
    with open(path, encoding='utf-8') as f:
        lines = f.read().split('\n')
    msgid = msgstr = None
    target = None
    in_header = True

    def flush():
        nonlocal msgid, msgstr, target
        if msgid is not None and msgid != '':
            entries[msgid] = msgstr or ''
        msgid = msgstr = target = None

    for line in lines:
        s = line.strip()
        if in_header:
            header.append(line)
            if s == '' and msgid == '':
                in_header = False
                header.pop()
                msgid = None
            elif s.startswith('msgid '):
                msgid = po_unescape(s[7:-1])
            continue
        if s.startswith('msgid '):
            flush()
            msgid = po_unescape(s[7:-1])
            target = 'id'
        elif s.startswith('msgstr '):
            msgstr = po_unescape(s[8:-1])
            target = 'str'
        elif s.startswith('"') and target == 'id':
            msgid += po_unescape(s[1:-1])
        elif s.startswith('"') and target == 'str':
            msgstr += po_unescape(s[1:-1])
        elif s == '':
            flush()
    flush()
    return header, entries


def write_po(path, header, messages, translations, kept):
    out = list(header)
    if out and out[-1].strip() != '':
        out.append('')
    for key, refs in messages.items():
        for ref in refs[:3]:
            out.append('#: ' + ref)
        if len(refs) > 3:
            out.append('#: ... (%d more)' % (len(refs) - 3))
        out.append('msgid "%s"' % po_escape(key))
        out.append('msgstr "%s"' % po_escape(translations.get(key, '')))
        out.append('')
    for key in kept:
        out.append('#: (not found in the source)')
        out.append('msgid "%s"' % po_escape(key))
        out.append('msgstr "%s"' % po_escape(translations[key]))
        out.append('')
    with open(path, 'w', encoding='utf-8') as f:
        f.write('\n'.join(out))


def placeholders(s):
    return sorted(set(re.findall(r'\{\d+\}', s)))


def main(argv):
    check = '--check' in argv
    keep = '--keep' in argv
    langs = [a for a in argv if not a.startswith('--')]
    if not langs:
        langs = sorted(f[:-3] for f in os.listdir(I18N_DIR) if f.endswith('.po'))
    messages = extract_all()
    status = 0
    for lang in langs:
        path = os.path.join(I18N_DIR, lang + '.po')
        header, translations = read_po(path)
        missing = [k for k in messages if not translations.get(k)]
        obsolete = [k for k in translations if k not in messages]
        bad = [k for k in messages if translations.get(k) and placeholders(k) != placeholders(translations[k])]
        print("%s: %d messages, %d translated, %d missing, %d obsolete, %d with placeholder mismatch"
              % (lang, len(messages), len(messages) - len(missing), len(missing), len(obsolete), len(bad)))
        for k in bad:
            print("  placeholder mismatch: %r" % k)
            status = 1
        if check:
            if missing:
                status = 1
        else:
            write_po(path, header, messages, translations, obsolete if keep else [])
    return status


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
