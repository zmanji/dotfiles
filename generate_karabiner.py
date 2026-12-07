#!/usr/bin/env python3

import os
import json
from dataclasses import dataclass, is_dataclass, replace, fields as datafields
from typing import Optional

# https://karabiner-elements.pqrs.org/docs/json/complex-modifications-manipulator-definition/


@dataclass(frozen=True)
class Ident:
    product_id: Optional[int] = None
    vendor_id: Optional[int] = None
    is_built_in_keyboard: Optional[bool] = None


@dataclass(frozen=True)
class Condition:
    _type: str
    description: Optional[str] = None
    identifiers: Optional[list[Ident]] = None
    bundle_identifiers: Optional[list[str]] = None
    name: Optional[str] = None
    value: Optional[int] = None


@dataclass(frozen=True)
class Modifiers:
    mandatory: list[str]
    optional: Optional[list[str]] = None


@dataclass(frozen=True)
class FromKey:
    key_code: str
    modifiers: Optional[Modifiers] = None

@dataclass(frozen=True)
class PointingButton:
    pointing_button: str


@dataclass(frozen=True)
class SetVariable:
    name: str
    value: int


@dataclass(frozen=True)
class ToKey:
    key_code: Optional[str] = None
    shell_command: Optional[str] = None
    send_user_command: Optional[dict] = None
    modifiers: Optional[list[str]] = None
    set_variable: Optional[SetVariable] = None


@dataclass(frozen=True)
class Manipulator:
    conditions: Optional[list[Condition]] = None
    _from: Optional[FromKey|PointingButton] = None
    to: Optional[list[ToKey]] = None
    to_if_alone: Optional[list[ToKey]] = None
    _type: str = "basic"


@dataclass(frozen=True)
class Rule:
    description: str
    manipulators: list[Manipulator]


class Encoder(json.JSONEncoder):
    def default(self, obj):
        if is_dataclass(obj):
            d = dict()
            for f in datafields(obj):
                name = f.name
                value = getattr(obj, f.name)
                if value is None:
                    continue
                if name == "_from":
                    name = "from"
                elif name == "_type":
                    name = "type"
                d[name] = getattr(obj, f.name)
            return self.default(d)
        elif isinstance(obj, (bool, str, int, float, list, tuple, dict, type(None))):
            return obj
        else:
            return super().default(obj)


internal_kb_cond = Condition(
    description="Internal Keyboard",
    _type="device_if",
    identifiers=[
        Ident(is_built_in_keyboard=True),
        Ident(product_id=628, vendor_id=1452),
        Ident(product_id=832, vendor_id=1452),
        Ident(product_id=627, vendor_id=1452),
    ],
)


# Redox uses QMK so the vendor id and product id comes from the firmware
# 0xFEED = 65261 is the default vendor id
# 0 is the default product id for any keyboard
# Falbatech is the vendor which should be good enough to uniqely identify but
# karabiner doesn't filter on vendor name. May need to revisit this if there
# is another QMK kb.
redox_kb_cond = Condition(
    description="Redox",
    _type="device_if",
    identifiers=[
        Ident(product_id=0, vendor_id=65261),
    ],
)

equals60_kb_cond = Condition(
    description="Equals 60",
    _type="device_if",
    identifiers=[Ident(product_id=30344, vendor_id=17011)],
)

imprint_kb_cond = Condition(
    description="Imprint",
    _type="device_if",
    identifiers=[Ident(product_id=0, vendor_id=17241)],
)

# MX Master 3S, used only over the Bolt receiver. Karabiner only sees the
# receiver (no serial). Not over Bluetooth: grabbing the Bluetooth mouse locks
# zm out of its HID++ channel.
mx_master = Condition(
    description="MX Master 3S (Bolt)",
    _type="device_if",
    identifiers=[Ident(product_id=50504, vendor_id=1133)],
)


mouse_forward = PointingButton(pointing_button="button5")
mouse_back = PointingButton(pointing_button="button4")

mouse_side = PointingButton(pointing_button="button6")


def generate_cmd_window_switch() -> list[Rule]:
    return [
        # No Cmd-Tab or Cmd-` rules: zm's [window_switcher] takes Cmd-Tab, Cmd-` and their
        # Shift forms itself. (A send_user_command rule would lift Cmd while Tab is held.)
        Rule(
            description="Use logitech mouse gesture button for zm's window switcher",
            manipulators=[
                Manipulator(
                    conditions=[mx_master],
                    _from=mouse_side,
                    to=[
                        zm_command("window_switcher", sticky=True)
                    ],
                )
            ],
        ),
    ]


def generate_internal_mods() -> list[Rule]:
    base_mods = Modifiers(mandatory=["fn"], optional=["caps_lock"])
    return [
        Rule(
            description="Change caps_lock to control when used as modifier, escape when used alone. (Internal Keyboard)",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(
                        key_code="caps_lock",
                        modifiers=Modifiers(
                            mandatory=[], optional=["shift", "command", "option"]
                        ),
                    ),
                    to=[ToKey(key_code="left_control")],
                    to_if_alone=[ToKey(key_code="escape")],
                ),
            ],
        ),
        Rule(
            description="Better Shifting: Parentheses on shift keys. (Internal Keyboard)",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="left_shift"),
                    to=[ToKey(key_code="left_shift")],
                    to_if_alone=[ToKey(key_code="9", modifiers=["left_shift"])],
                ),
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="right_shift"),
                    to=[ToKey(key_code="right_shift")],
                    to_if_alone=[ToKey(key_code="0", modifiers=["right_shift"])],
                ),
            ],
        ),
        Rule(
            description="Change Fn + h/j/k/l to Arrows (Internal Keyboard)",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="h", modifiers=base_mods),
                    to=[ToKey(key_code="left_arrow")],
                ),
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="j", modifiers=base_mods),
                    to=[ToKey(key_code="down_arrow")],
                ),
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="k", modifiers=base_mods),
                    to=[ToKey(key_code="up_arrow")],
                ),
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="l", modifiers=base_mods),
                    to=[ToKey(key_code="right_arrow")],
                ),
            ],
        ),
    ]


ctrl_k = FromKey(key_code="k", modifiers=Modifiers(mandatory=["control"]))
ctrl_j = FromKey(key_code="j", modifiers=Modifiers(mandatory=["control"]))

ctrl_k_opt = FromKey(
    key_code="k", modifiers=Modifiers(mandatory=["control"], optional=["shift"])
)
ctrl_j_opt = FromKey(
    key_code="j", modifiers=Modifiers(mandatory=["control"], optional=["shift"])
)


def generate_imessage() -> list[Rule]:
    imessage_cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^com\.apple\.MobileSMS$"],
    )

    return [
        Rule(
            description="[iMessage] use C-j to navigate down conversation list",
            manipulators=[
                Manipulator(
                    conditions=[imessage_cond],
                    _from=ctrl_j,
                    to=[ToKey(key_code="tab", modifiers=["left_control"])],
                )
            ],
        ),
        Rule(
            description="[iMessage] use C-k to navigate up conversation list",
            manipulators=[
                Manipulator(
                    conditions=[imessage_cond],
                    _from=ctrl_k,
                    to=[ToKey(key_code="tab", modifiers=["left_control", "shift"])],
                )
            ],
        ),
        Rule(
            description="[iMessage] use logitech mouse back to naviagate down conversation list",
            manipulators=[
                Manipulator(
                    conditions=[imessage_cond, mx_master],
                    _from=mouse_back,
                    to=[ToKey(key_code="tab", modifiers=["left_control"])],
                )
            ],
        ),
        Rule(
            description="[iMessage] use logitech mouse forward to naviagate up conversation list",
            manipulators=[
                Manipulator(
                    conditions=[imessage_cond, mx_master],
                    _from=mouse_forward,
                    to=[ToKey(key_code="tab", modifiers=["left_control", "shift"])],
                )
            ],
        ),
    ]


def generate_spotify() -> list[Rule]:
    cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^com\.spotify\.client$"],
    )
    return [
        Rule(
            description="[Spotify] use C-j for down",
            manipulators=[
                Manipulator(
                    conditions=[cond], _from=ctrl_j, to=[ToKey(key_code="down_arrow")]
                )
            ],
        ),
        Rule(
            description="[Spotify] use C-k for up",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=ctrl_k,
                    to=[ToKey(key_code="up_arrow")],
                )
            ],
        ),
        Rule(
            description="[Spotify] use C-h to go previous track",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=FromKey(
                        key_code="h",
                        modifiers=Modifiers(mandatory=["control"]),
                    ),
                    to=[ToKey(key_code="left_arrow", modifiers=["command"])],
                )
            ],
        ),
        Rule(
            description="[Spotify] use C-l to go next track",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=FromKey(
                        key_code="l",
                        modifiers=Modifiers(mandatory=["control"]),
                    ),
                    to=[ToKey(key_code="right_arrow", modifiers=["command"])],
                )
            ],
        ),
    ]


def generate_slack() -> list[Rule]:
    cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^com\.tinyspeck\.slackmacgap$"],
    )

    return [
        Rule(
            description="[Slack] use C-j for prev convo",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=ctrl_j_opt,
                    to=[ToKey(key_code="down_arrow", modifiers=["option"])],
                )
            ],
        ),
        Rule(
            description="[Slack] use C-k for next convo",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=ctrl_k_opt,
                    to=[ToKey(key_code="up_arrow", modifiers=["option"])],
                )
            ],
        ),
    ]


def generate_discord() -> list[Rule]:
    cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^com\.hnc\.Discord$"],
    )

    return [
        Rule(
            description="[Discord] use C-j for prev convo",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=ctrl_j,
                    to=[ToKey(key_code="down_arrow", modifiers=["option"])],
                )
            ],
        ),
        Rule(
            description="[Discord] use C-k for next convo",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=ctrl_k,
                    to=[ToKey(key_code="up_arrow", modifiers=["option"])],
                )
            ],
        ),
    ]


def generate_alfred() -> list[Rule]:
    cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^com\.runningwithcrayons\.Alfred$"],
    )

    return [
        Rule(
            description="[Alfred] use C-j for down",
            manipulators=[
                Manipulator(
                    conditions=[cond], _from=ctrl_j, to=[ToKey(key_code="down_arrow")]
                )
            ],
        ),
        Rule(
            description="[Alfred] use C-k for up",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=ctrl_k,
                    to=[ToKey(key_code="up_arrow")],
                )
            ],
        ),
    ]


def generate_firefox() -> list[Rule]:
    cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^org\.mozilla\.firefox$"],
    )
    return [
        Rule(
            # Can't rebind Cmd-t in firefox
            description="[firefox] Cmd-t to Cmd-Control-t for custom binding",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=FromKey(
                        key_code="t", modifiers=Modifiers(mandatory=["command"])
                    ),
                    to=[ToKey(key_code="t", modifiers=["control", "command"])],
                )
            ],
        ),
        Rule(
            # Can't rebind Cmd-l in firefox
            description="[firefox] Cmd-l to Cmd-Control-l for custom binding",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=FromKey(
                        key_code="l", modifiers=Modifiers(mandatory=["command"])
                    ),
                    to=[ToKey(key_code="l", modifiers=["control", "command"])],
                )
            ],
        ),
        Rule(
            # Can't rebind Cmd-n in firefox
            description="[firefox] Cmd-n to Cmd-Control-n for custom binding",
            manipulators=[
                Manipulator(
                    conditions=[cond],
                    _from=FromKey(
                        key_code="n", modifiers=Modifiers(mandatory=["command"])
                    ),
                    to=[ToKey(key_code="n", modifiers=["control", "command"])],
                )
            ],
        ),
    ]


def generate_kitty() -> list[Rule]:
    cond = Condition(
        _type="frontmost_application_if",
        bundle_identifiers=["^net\.kovidgoyal\.kitty$"],
    )

    nav_mode = Condition(
        _type="variable_if",
        name="kitty_nav_mode",
        value=1,
    )

    not_nav_mode = Condition(
        _type="variable_if",
        name="kitty_nav_mode",
        value=0,
    )

    def kitty_command(cmd):
        kitty_command_prefix = (
            "/opt/homebrew/bin/kitty @ --to=unix:/Users/zmanji/.run/kitty.socket "
        )
        return ToKey(shell_command=kitty_command_prefix + cmd)

    return [
        Rule(
            description="[kitty] use Cmd-w for nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, not_nav_mode],
                    _from=FromKey(
                        key_code="w", modifiers=Modifiers(mandatory=["command"])
                    ),
                    to=[
                        ToKey(set_variable=SetVariable(name="kitty_nav_mode", value=1)),
                        kitty_command("set-colors -a 'background=#5b6268'"),
                    ],
                )
            ],
        ),
        Rule(
            description="[kitty] [Internal Keybord] use caps lock to escape nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode, internal_kb_cond],
                    _from=FromKey(key_code="caps_lock"),
                    to=[
                        ToKey(set_variable=SetVariable(name="kitty_nav_mode", value=0)),
                        kitty_command("set-colors -a --reset"),
                    ],
                )
            ],
        ),
        Rule(
            description="[kitty] esc to escape nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="escape"),
                    to=[
                        ToKey(set_variable=SetVariable(name="kitty_nav_mode", value=0)),
                        kitty_command("set-colors -a --reset"),
                    ],
                )
            ],
        ),
        Rule(
            description="[kitty] h is left in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="h"),
                    to=[kitty_command("kitten neighbor.py left")],
                )
            ],
        ),
        Rule(
            description="[kitty] l is right in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="l"),
                    to=[kitty_command("kitten neighbor.py right")],
                )
            ],
        ),
        Rule(
            description="[kitty] j is down in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="j"),
                    to=[kitty_command("kitten neighbor.py bottom")],
                )
            ],
        ),
        Rule(
            description="[kitty] k is up in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="k"),
                    to=[kitty_command("kitten neighbor.py top")],
                )
            ],
        ),
        Rule(
            description="[kitty] q is close window in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="q"),
                    to=[kitty_command("close-window")],
                )
            ],
        ),
        Rule(
            description="[kitty] K is next tab in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(
                        key_code="k", modifiers=Modifiers(mandatory=["shift"])
                    ),
                    to=[kitty_command("kitten tab.py next")],
                )
            ],
        ),
        Rule(
            description="[kitty] J is previous tab in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(
                        key_code="j", modifiers=Modifiers(mandatory=["shift"])
                    ),
                    to=[kitty_command("kitten tab.py previous")],
                )
            ],
        ),
        Rule(
            description="[kitty] v is new split in nav mode",
            manipulators=[
                Manipulator(
                    conditions=[cond, nav_mode],
                    _from=FromKey(key_code="v"),
                    to=[kitty_command("new-window")],
                )
            ],
        ),
        Rule(
            description="[kitty] use logitech mouse forward is next tab",
            manipulators=[
                Manipulator(
                    conditions=[cond, mx_master],
                    _from=mouse_forward,
                    to=[kitty_command("kitten tab.py next")],
                )
            ],
        ),
        Rule(
            description="[kitty] use logitech mouse back is prev tab",
            manipulators=[
                Manipulator(
                    conditions=[cond, mx_master],
                    _from=mouse_back,
                    to=[kitty_command("kitten tab.py previous")],
                )
            ],
        ),
    ]


# Sends zm a message on its own socket (the endpoint). No process is started per press, so
# fast repeats aren't dropped as with shell_command.
zm_socket = os.path.expanduser("~/Library/Application Support/zm/karabiner.sock")


def zm_command(command, **args):
    return ToKey(send_user_command={"endpoint": zm_socket, "payload": {"command": command, **args}})


def move_window(to, key):
    # key: the letter pressed, so zm's switcher can take it while it's open
    return zm_command("move_window", to=to, key=key)


# This used to live in hammerspoon, but there was too much flakyness when
# trying to swtich between the internal vs external bindings
def generate_window_external(name: str, condition: Condition) -> list[Rule]:
    hyper = Modifiers(mandatory=["command", "shift", "option", "control"])
    return [
        Rule(
            description=f"[window management] [{name}] hyper h is move window left",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="h", modifiers=hyper),
                    to=[move_window("left", "h")],
                )
            ],
        ),
        Rule(
            description=f"[window management] [{name}] hyper l is move window right",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="l", modifiers=hyper),
                    to=[move_window("right", "l")],
                )
            ],
        ),
        Rule(
            description=f"[window management] [{name}] hyper k is move window up",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="k", modifiers=hyper),
                    to=[move_window("top", "k")],
                )
            ],
        ),
        Rule(
            description=f"[window management] [{name}] hyper j is move window down",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="j", modifiers=hyper),
                    to=[move_window("bottom", "j")],
                )
            ],
        ),
        Rule(
            description=f"[window management] [{name}] hyper f is maximize window",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="f", modifiers=hyper),
                    to=[move_window("full", "f")],
                )
            ],
        ),
        Rule(
            description=f"[app switcher] [{name}] hyper space opens the zm switcher",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="spacebar", modifiers=hyper),
                    to=[zm_command("switcher")],
                )
            ],
        ),
        Rule(
            description=f"[window management] [{name}] hyper w opens zm window mode",
            manipulators=[
                Manipulator(
                    conditions=[condition],
                    _from=FromKey(key_code="w", modifiers=hyper),
                    to=[zm_command("window_mode")],
                )
            ],
        ),
    ]


# This used to live in hammerspoon, but there was too much flakyness when
# trying to swtich between the internal vs external bindings
def generate_window_internal() -> list[Rule]:
    internal_kb = Modifiers(mandatory=["command", "option"])
    return [
        Rule(
            description="[window management] [Internal Keyboard] cmd+alt h is move window left",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="h", modifiers=internal_kb),
                    to=[move_window("left", "h")],
                )
            ],
        ),
        Rule(
            description="[window management] [Internal Keyboard] cmd+alt l is move window right",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="l", modifiers=internal_kb),
                    to=[move_window("right", "l")],
                )
            ],
        ),
        Rule(
            description="[window management] [Internal Keyboard] cmd+alt k is move window up",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="k", modifiers=internal_kb),
                    to=[move_window("top", "k")],
                )
            ],
        ),
        Rule(
            description="[window management] [Internal Keyboard] cmd+alt j is move window down",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="j", modifiers=internal_kb),
                    to=[move_window("bottom", "j")],
                )
            ],
        ),
        Rule(
            description="[window management] [Internal Keyboard] cmd+alt f is maximize window",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="f", modifiers=internal_kb),
                    to=[move_window("full", "f")],
                )
            ],
        ),
        Rule(
            description="[app switcher] [Internal Keyboard] cmd+alt space opens the zm switcher",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="spacebar", modifiers=internal_kb),
                    to=[zm_command("switcher")],
                )
            ],
        ),
        # Takes cmd+alt w (Close All in Finder and Preview) from apps on the laptop keyboard.
        Rule(
            description="[window management] [Internal Keyboard] cmd+alt w opens zm window mode",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="w", modifiers=internal_kb),
                    to=[zm_command("window_mode")],
                )
            ],
        ),
    ]


# Pinky-free switcher trigger: a left thumb tap. The Imprint sends F20 from its
# left L1 thumb key (Vial LT(1, KC_F20): tap F20, hold layer 1)
def generate_leader() -> list[Rule]:
    return [
        Rule(
            description="[app switcher] [Imprint] F20 (left L1 tap) opens the zm switcher",
            manipulators=[
                Manipulator(
                    conditions=[imprint_kb_cond],
                    _from=FromKey(key_code="f20"),
                    to=[zm_command("switcher")],
                )
            ],
        ),
        Rule(
            description="[app switcher] [Internal Keyboard] left cmd tapped alone opens the zm switcher",
            manipulators=[
                Manipulator(
                    conditions=[internal_kb_cond],
                    _from=FromKey(key_code="left_command", modifiers=Modifiers(mandatory=[], optional=["any"])),
                    to=[ToKey(key_code="left_command")],
                    to_if_alone=[zm_command("switcher")],
                ),
            ],
        ),
    ]


# zm's click mode (replaced Homerow, 2026-12-07): labels on what can be clicked in the
# front window and the menu bar. Every keyboard; control+space with nothing else held
# (hyper+space stays the switcher), caps_lock as control included.
def generate_click_mode() -> list[Rule]:
    return [
        Rule(
            description="[click mode] control space opens zm's click mode",
            manipulators=[
                Manipulator(
                    _from=FromKey(key_code="spacebar", modifiers=Modifiers(mandatory=["control"], optional=["caps_lock"])),
                    to=[zm_command("click_mode")],
                )
            ],
        ),
    ]


def generate_rules() -> list[Rule]:
    return (
        generate_leader()
        + generate_click_mode()
        + generate_window_internal()
        + generate_window_external("Redox", redox_kb_cond)
        + generate_window_external("Equals 60", equals60_kb_cond)
        + generate_window_external("Imprint", imprint_kb_cond)
        + generate_firefox()
        + generate_kitty()
        + generate_alfred()
        + generate_discord()
        + generate_slack()
        + generate_spotify()
        + generate_imessage()
        + generate_internal_mods()
        + generate_cmd_window_switch()
    )


def main():
    path = os.path.expanduser("~/.config/karabiner/karabiner.json")

    # generate the rules
    rules = generate_rules()

    # read the existing config
    with open(path, "r") as cfgfile:
        cfg = json.load(cfgfile)
        # swap the rules into the config
        cfg["profiles"][0]["complex_modifications"]["rules"] = rules

    # read the existing config
    with open(path, "w") as cfgfile:
        # write out the config
        json.dump(cfg, cfgfile, cls=Encoder, indent=4)


if __name__ == "__main__":
    main()
