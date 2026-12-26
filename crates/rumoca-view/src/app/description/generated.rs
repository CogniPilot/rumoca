// Generated from Rumoca.GUI.DisplayOptions by cargo sim-gui.
use super::{Action, Dialog, Field, Kind, OptionLabel, Theme, rgb};

pub const DIALOG: Dialog = Dialog {
    label: "Display options",
    width: 494.0,
    inset: 24.0,
    gap: 12.0,
    font_size: 15.0,
    target: 44.0,
    margin: 10.0,
    compact_width: 440.0,
    compact_height: 560.0,
    compact_inset: 12.0,
    compact_gap: 6.0,
    inline_width: 520.0,
    inline_label_width: 140.0,
    swatch_height: 63.0,
    action_width: 116.0,
};

pub const THEMES: &[Theme] = &[
    Theme {
        value: "ocean",
        label: "Ocean",
        canvas: rgb(0x081C28),
        panel: rgb(0x102D3C),
        field: rgb(0x183D50),
        line: rgb(0x355668),
        text: rgb(0xF0F9FF),
        muted: rgb(0xAEC7D5),
        accent: rgb(0x7EE1CC),
        on_accent: rgb(0x07292B),
        highlight: rgb(0xFFB454),
    },
    Theme {
        value: "daylight",
        label: "Daylight",
        canvas: rgb(0xDCE8EF),
        panel: rgb(0xFFFFFF),
        field: rgb(0xECF2F7),
        line: rgb(0xB8CBD8),
        text: rgb(0x102834),
        muted: rgb(0x445E70),
        accent: rgb(0x006C66),
        on_accent: rgb(0xFFFFFF),
        highlight: rgb(0xBA5200),
    },
    Theme {
        value: "contrast",
        label: "Contrast",
        canvas: rgb(0x030405),
        panel: rgb(0x091017),
        field: rgb(0x19202B),
        line: rgb(0xA2AEBC),
        text: rgb(0xFFFFFF),
        muted: rgb(0xE3EAF1),
        accent: rgb(0xFFE05C),
        on_accent: rgb(0x171202),
        highlight: rgb(0x64DDFB),
    },
];

pub(super) const FIELDS: &[Field] = &[
    Field {
        row: 1,
        label: "Theme",
        key: "",
        initial: "ocean",
        kind: Kind::Theme,
    },
    Field {
        row: 2,
        label: "Text size",
        key: "",
        initial: "100",
        kind: Kind::Scale(&[
            OptionLabel {
                value: "100",
                label: "100%",
            },
            OptionLabel {
                value: "125",
                label: "125%",
            },
            OptionLabel {
                value: "150",
                label: "150%",
            },
        ]),
    },
    Field {
        row: 3,
        label: "GUI rendering",
        key: "",
        initial: "auto",
        kind: Kind::Device(&[
            OptionLabel {
                value: "auto",
                label: "Auto",
            },
            OptionLabel {
                value: "gpu",
                label: "GPU",
            },
            OptionLabel {
                value: "cpu",
                label: "CPU",
            },
        ]),
    },
    Field {
        row: 4,
        label: "Show frame rate",
        key: "",
        initial: "false",
        kind: Kind::Stats,
    },
    Field {
        row: 5,
        label: "Reset",
        key: "",
        initial: "",
        kind: Kind::Action(Action::Reset),
    },
    Field {
        row: 5,
        label: "Cancel",
        key: "Escape",
        initial: "",
        kind: Kind::Action(Action::Cancel),
    },
    Field {
        row: 5,
        label: "Apply",
        key: "Enter",
        initial: "",
        kind: Kind::Action(Action::Submit),
    },
];
