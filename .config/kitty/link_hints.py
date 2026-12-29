"""Hint plain-text URLs, OSC 8 hyperlinks *and* local paths in a single pass.

kitty's hints kitten can do `--type url` (URLs printed as text) or
`--type hyperlink` (OSC 8 links whose URL is hidden behind other text),
but not both at once. A `--customize-processing` script could combine
them, except it only receives the screen text with escape codes stripped,
so it can't see the hyperlinks.

This kitten works around that. It grabs the screen once *with* escape
codes, saves it to a temp file for link_hints_marks.py to parse, and
starts hints on that exact same text so the offsets line up.

Paths printed as text are hinted too, if they exist on disk.

Usage in kitty.conf (extra args are passed through to hints):

    map kitty_mod+f>f kitten link_hints.py --alphabet asdfjklweui
"""

import os
import tempfile

from kittens.tui.handler import result_handler


def main(args: list[str]) -> None:
    pass


@result_handler(no_ui=True)
def handle_result(args: list[str], answer: None, target_window_id: int, boss) -> None:
    w = boss.window_id_map.get(target_window_id)
    if w is None:
        return
    # Same call kitty makes for hints' own 'screen-ansi' input.
    screen = w.as_text(as_ansi=True, add_wrap_markers=True)
    fd, path = tempfile.mkstemp(prefix='kitty-link-hints-', suffix='.txt')
    with os.fdopen(fd, 'w', encoding='utf-8', newline='') as f:
        f.write(screen)
    boss.run_kitten_with_metadata(
        'hints',
        [*args[1:], '--customize-processing', 'link_hints_marks.py', path],
        input_data=screen,
        window=w,
    )
