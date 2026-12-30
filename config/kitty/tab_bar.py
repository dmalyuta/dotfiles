"""Custom powerline tab bar with an opaque background strip.

kitty applies `background_opacity` to every cell whose background equals the
tab bar screen's `default_bg` (`tab_bar_background`, or `background` when
unset). That leaves the active/inactive tabs opaque while the empty strip to
their right turns translucent.

With `tab_bar_background` left unset (so `default_bg` stays `#000000`), this
wrapper draws the standard powerline tabs against an explicit `#141414` bar
color and fills the remaining cells to the right edge with it. Because
`#141414 != default_bg`, kitty renders the entire tab bar — including the
trailing powerline separator and sub-cell right margin — fully opaque.
"""

from kitty.fast_data_types import Screen
from kitty.rgb import Color
from kitty.tab_bar import DrawData, ExtraData, TabBarData, as_rgb, draw_tab_with_powerline

BAR_BG = Color(0x14, 0x14, 0x14)


def draw_tab(
    draw_data: DrawData,
    screen: Screen,
    tab: TabBarData,
    before: int,
    max_tab_length: int,
    index: int,
    is_last: bool,
    extra_data: ExtraData,
) -> int:
    end = draw_tab_with_powerline(
        draw_data._replace(default_bg=BAR_BG),
        screen,
        tab,
        before,
        max_tab_length,
        index,
        is_last,
        extra_data,
    )
    if is_last and not extra_data.for_layout and screen.cursor.x < screen.columns:
        screen.cursor.bg = as_rgb(int(BAR_BG))
        screen.draw(' ' * (screen.columns - screen.cursor.x))
    return end
