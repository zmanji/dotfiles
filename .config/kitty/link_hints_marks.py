"""Hints `--customize-processing` script used by link_hints.py.

Marks OSC 8 hyperlinks, URLs visible as text, and paths visible as text
that exist on disk. The only extra argument is the path of a temp file
holding the screen with escape codes (written by link_hints.py). The file
is deleted after reading.
"""

import os
import re
from pathlib import Path

# Same escape-stripping pattern the hints kitten uses (kittens/hints/marks.go).
ESCAPES = re.compile(r'\x1b(?:\[[0-9;:]*?m|\].*?\x1b\\)')


def parse_hyperlinks(raw: str) -> tuple[str, list[tuple[int, int, str]]]:
    """Strip escapes from raw, returning (text, [(start, end, url), ...])."""
    parts: list[str] = []
    links: list[tuple[int, int, str]] = []
    pos = last = 0
    active: tuple[str, int] | None = None
    for m in ESCAPES.finditer(raw):
        chunk = raw[last:m.start()]
        parts.append(chunk)
        pos += len(chunk)
        last = m.end()
        esc = m.group()
        if not esc.startswith('\x1b]8'):
            continue
        if active:
            links.append((active[1], pos, active[0]))
            active = None
        _, sep, url = esc[4:-2].partition(';')
        if sep and url:
            active = (url, pos)
    tail = raw[last:]
    parts.append(tail)
    pos += len(tail)
    if active:
        links.append((active[1], pos, active[0]))
    return ''.join(parts), [link for link in links if link[0] < link[1]]


# Mirrors kitty's url hints: default url_prefixes, URL code points, and
# soft-wrapped lines (a bare \r; a hard line break is \r\n).
def url_regex() -> re.Pattern[str]:
    from kitty.options.types import defaults

    prefixes = '|'.join(map(re.escape, defaults.url_prefixes))
    chars = r"[A-Za-z0-9!$&#'/:;@_~()*+,\-.=?% -\U0010fffd]"
    return re.compile(rf'(?:{prefixes})://(?:{chars}|\r(?!\n)){{3,}}')


CLOSERS = {'(': ')', '[': ']', '{': '}', '<': '>', '*': '*', '"': '"', "'": "'", '“': '”', '‘': '’'}


def index_of_closing_bracket(text: str, opener: str, closer: str) -> int:
    if opener not in '([{<':
        return text.find(closer)
    depth = 0
    for i, ch in enumerate(text):
        if ch == opener:
            depth += 1
        elif ch == closer:
            if depth == 0:
                return i
            depth -= 1
    return -1


def trim_url(text: str, s: int, e: int) -> tuple[int, int]:
    # Port of the "url" post-processor in kittens/hints/marks.go.
    if text[max(0, s - 5):s] == 'link:':  # asciidoc
        idx = text.rfind('[', s, e)
        if idx > -1:
            e = idx
    while e > s + 1 and text[e - 1] in ',.?!':
        e -= 1
    if s > 0 and (q := CLOSERS.get(text[s - 1])):
        idx = index_of_closing_bracket(text[s:e], text[s - 1], q)
        if idx > 0:
            e = s + idx
    if text[e - 2:e] == '`_':  # reStructuredText
        e -= 2
    return s, e


# A run of characters likely to be a path, allowing soft wraps. Stopping at ':'
# drops the line number from path:line. Paths containing spaces aren't found.
PATH = re.compile(r"""(?:[^\s\0:;,|=`"'“”‘’()\[\]{}<>]|\r(?!\n))+""")


def path_url(candidate: str, cwd: str) -> str | None:
    """Return a file:// URL if candidate names something that exists."""
    if not any(c.isalnum() for c in candidate):  # '/', '..', '~'
        return None
    path = os.path.join(cwd, os.path.expanduser(candidate))
    # Without a slash only accept files with an extension, otherwise ordinary
    # words that happen to match a directory name would get hints.
    if '/' in candidate:
        found = os.path.exists(path)
    else:
        found = '.' in candidate and os.path.isfile(path)
    return Path(os.path.abspath(path)).as_uri() if found else None


LAYOUT = '\0\r\n'


def map_links(stripped: str, text: str, links: list[tuple[int, int, str]]) -> list[tuple[int, int, str, bool]]:
    """Move link offsets from our stripped screen onto the text hints gave us.

    Before stripping escapes, hints reformats its input (convert_text in
    kittens/hints/main.go): it pads each line with \\0 to the window width
    and rewrites the \\r/\\n line endings. So walk both strings together,
    skipping those layout characters, and map each visible character. Any
    other difference means we parsed the screen differently from hints, and
    we return no links rather than put hints in the wrong place.
    """
    pos: list[int | None] = [None] * len(stripped)
    i = j = 0
    while i < len(stripped):
        if j < len(text) and stripped[i] == text[j]:
            pos[i] = j
            i += 1
            j += 1
        elif j < len(text) and text[j] in LAYOUT:
            j += 1
        elif stripped[i] in LAYOUT:
            i += 1
        else:
            return []
    ans = []
    for s, e, url in links:
        mapped = [p for p in pos[s:e] if p is not None]
        if mapped:
            ans.append((mapped[0], mapped[-1] + 1, url, True))
    return ans


def clean(s: str) -> str:
    return s.replace('\0', '').replace('\r', '').replace('\n', '')


def mark(text, args, Mark, extra_cli_args, *a):
    spans: list[tuple[int, int, str, bool]] = []

    if extra_cli_args:
        path = extra_cli_args[0]
        try:
            # newline='' so the \r wrap markers survive intact.
            with open(path, encoding='utf-8', newline='') as f:
                raw = f.read()
        except OSError:
            raw = None
        else:
            os.remove(path)
        if raw is not None:
            stripped, links = parse_hyperlinks(raw)
            spans.extend(map_links(stripped, text, links))

    taken = [(s, e) for s, e, _, _ in spans]
    for m in url_regex().finditer(text):
        s, e = trim_url(text, *m.span())
        if e - s < 3 or any(s < te and ts < e for ts, te in taken):
            continue
        spans.append((s, e, clean(text[s:e]), False))

    # Relative paths resolve against the cwd of the window being hinted, which
    # is where kitty starts the hints kitten.
    cwd = os.getcwd()
    taken = [(s, e) for s, e, _, _ in spans]
    for m in PATH.finditer(text):
        s, e = m.span()
        while s < e and text[s] == '\r':
            s += 1
        while e > s and text[e - 1] in '\r.!?':
            e -= 1
        if s == e or any(s < te and ts < e for ts, te in taken):
            continue
        if url := path_url(clean(text[s:e]), cwd):
            spans.append((s, e, url, False))

    spans.sort()
    for idx, (s, e, url, is_link) in enumerate(spans):
        yield Mark(idx, s, e, url, {'hyperlink': is_link})


def handle_result(args, data, target_window_id, boss, extra_cli_args, *a):
    w = boss.window_id_map.get(target_window_id)
    if w is None:
        return
    for url, gd in zip(data['match'], data['groupdicts']):
        if url:
            # hyperlink_id=1 routes through kitty's hyperlink handling (same as
            # --type hyperlink); 0 is a plain open via open_actions/open_url_with.
            w.open_url(url, hyperlink_id=1 if (gd or {}).get('hyperlink') else 0, cwd=data.get('cwd'))
