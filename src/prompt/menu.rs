//! A menu to pick an item from, like zsh's menu select.
//!
//! While the menu is open, the line shows the text of the selected item and
//! the menu is drawn under it. Items are arranged in columns, filled from top
//! to bottom as `ls` does. The menu does not know what the items are.
use unicode_width::UnicodeWidthChar;
use unicode_width::UnicodeWidthStr;

use crate::prompt::key::Key;

/// Space between columns.
const GAP: usize = 2;

/// Highlights the selected item.
const SELECTED: &str = "\x1b[7m";
const RESET: &str = "\x1b[0m";

/// An entry of the menu.
#[derive(Debug, Clone, PartialEq)]
pub struct MenuItem {
    /// The name shown in the menu.
    pub label: String,
    /// The text to put in the line.
    pub insert: String,
}

/// What a key press did to the menu.
#[derive(Debug, PartialEq)]
pub enum Step {
    /// Nothing changed.
    Stay,
    /// Another item was selected: show it in the line.
    Select,
    /// Close the menu keeping the selected item.
    Accept,
    /// Close the menu, and put back what was typed.
    Cancel,
    /// Close the menu keeping the selected item, and handle the key
    /// as usual.
    Pass,
}

pub struct Menu {
    /// Where the text of the selected item starts in the line.
    start: usize,
    /// The text which was replaced by the items.
    original: String,
    items: Vec<MenuItem>,
    selected: usize,
    /// The first row shown, if the menu is taller than the screen.
    scroll: usize,
}

impl Menu {
    /// Opens a menu with the first item selected. `items` must not be empty.
    /// They replace `original`, the text from `start` to the cursor.
    pub fn new(items: Vec<MenuItem>, start: usize, original: String) -> Menu {
        Menu {
            start,
            original,
            items,
            selected: 0,
            scroll: 0,
        }
    }

    pub fn start(&self) -> usize {
        self.start
    }

    pub fn original(&self) -> &str {
        &self.original
    }

    /// The text for the selected item.
    pub fn insert_text(&self) -> &str {
        &self.items[self.selected].insert
    }

    /// Handles a key press while the menu is open.
    pub fn key(&mut self, key: Key, columns: usize) -> Step {
        let layout = Layout::new(&self.items, columns);
        let selected = match key {
            Key::Tab | Key::Down | Key::Ctrl('n') => layout.next(self.selected),
            Key::BackTab | Key::Up | Key::Ctrl('p') => layout.previous(self.selected),
            Key::Right => layout.right(self.selected),
            Key::Left => layout.left(self.selected),
            Key::Enter => return Step::Accept,
            Key::Escape | Key::Ctrl('g') => return Step::Cancel,
            Key::Unknown => return Step::Stay,
            _ => return Step::Pass,
        };

        if selected == self.selected {
            return Step::Stay;
        }

        self.selected = selected;
        Step::Select
    }

    /// Returns the rows to draw under the line. At most half of the screen
    /// (`screen_rows`) is used, and `line_rows` are left for the prompt and
    /// the line.
    pub fn rows(&mut self, columns: usize, screen_rows: usize, line_rows: usize) -> Vec<String> {
        let layout = Layout::new(&self.items, columns);
        let available = screen_rows.saturating_sub(line_rows);
        let visible = layout.height.min((screen_rows / 2).max(3)).min(available);
        if visible == 0 {
            return Vec::new();
        }

        // Scroll just enough to show the selected row, but not beyond the end:
        // the menu becomes shorter on a wider screen.
        let selected_row = layout.row_of(self.selected);
        let lowest = (selected_row + 1).saturating_sub(visible);
        self.scroll = self.scroll.min(layout.height - visible).clamp(lowest, selected_row);

        let mut rows = Vec::new();
        for row in self.scroll..self.scroll + visible {
            rows.push(self.paint_row(&layout, row));
        }

        rows
    }

    fn paint_row(&self, layout: &Layout, row: usize) -> String {
        let mut line = String::new();
        let mut col = 0;
        while let Some(index) = layout.index_at(row, col) {
            let name = truncate(&self.items[index].label, layout.max_name);
            let padding = " ".repeat(layout.widths[col].saturating_sub(name.width()));
            let has_next = layout.index_at(row, col + 1).is_some();

            if index == self.selected {
                // Highlight the whole column, including the padding.
                line.push_str(&format!("{}{}{}{}", SELECTED, name, padding, RESET));
            } else {
                line.push_str(&name);
                if has_next {
                    line.push_str(&padding);
                }
            }

            if has_next {
                line.push_str(&" ".repeat(GAP));
            }

            col += 1;
        }

        line
    }
}

/// Cuts `text` to at most `max` columns.
pub fn truncate(text: &str, max: usize) -> String {
    let mut out = String::new();
    let mut width = 0;
    for c in text.chars() {
        let w = c.width().unwrap_or(0);
        if width + w > max {
            break;
        }

        out.push(c);
        width += w;
    }

    out
}

/// How `count` names are arranged on a screen `columns` wide.
#[derive(Debug, Clone, PartialEq)]
struct Layout {
    count: usize,
    /// The number of rows.
    height: usize,
    /// The width of each column, without the gap: that of its longest name.
    widths: Vec<usize>,
    /// The width available to a name.
    max_name: usize,
}

impl Layout {
    fn new(items: &[MenuItem], columns: usize) -> Layout {
        // Leave the last column empty so that rows never wrap.
        let usable = columns.saturating_sub(1).max(1);
        let mut name_widths = Vec::new();
        for item in items {
            name_widths.push(item.label.width().min(usable));
        }

        // Use as few rows as possible. No more columns than this fit even
        // if all names are one column wide.
        let count = items.len();
        let most_columns = ((usable + GAP) / (1 + GAP)).max(1);
        let height = count.div_ceil(most_columns).max(1);
        let mut layout = Layout::with_height(&name_widths, height, usable);
        while layout.height < count && layout.total_width() > usable {
            layout = Layout::with_height(&name_widths, layout.height + 1, usable);
        }

        layout
    }

    /// Fills columns with `height` names each.
    fn with_height(name_widths: &[usize], height: usize, max_name: usize) -> Layout {
        let mut widths = Vec::new();
        for column in name_widths.chunks(height) {
            let mut widest = 0;
            for width in column {
                widest = widest.max(*width);
            }

            widths.push(widest);
        }

        Layout {
            count: name_widths.len(),
            height,
            widths,
            max_name,
        }
    }

    /// The width of all the columns with the gaps between them.
    fn total_width(&self) -> usize {
        let mut total = 0;
        for width in &self.widths {
            total += *width;
        }

        total + GAP * self.widths.len().saturating_sub(1)
    }

    fn columns(&self) -> usize {
        self.widths.len()
    }

    fn row_of(&self, index: usize) -> usize {
        index % self.height
    }

    /// The index of the item at the row and column, if there is one.
    fn index_at(&self, row: usize, col: usize) -> Option<usize> {
        let index = col * self.height + row;
        if row < self.height && index < self.count {
            Some(index)
        } else {
            None
        }
    }

    /// The next item, going down the column and on to the next one.
    fn next(&self, index: usize) -> usize {
        (index + 1) % self.count
    }

    fn previous(&self, index: usize) -> usize {
        (index + self.count - 1) % self.count
    }

    /// The item to the right, wrapping around in the same row.
    fn right(&self, index: usize) -> usize {
        let row = self.row_of(index);
        let col = index / self.height;
        match self.index_at(row, col + 1) {
            Some(next) => next,
            None => row,
        }
    }

    /// The item to the left, wrapping around in the same row.
    fn left(&self, index: usize) -> usize {
        let row = self.row_of(index);
        let col = index / self.height;
        if col > 0 {
            return (col - 1) * self.height + row;
        }

        // The last column may be shorter.
        let mut col = self.columns() - 1;
        loop {
            if let Some(index) = self.index_at(row, col) {
                return index;
            }

            col -= 1;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn items(labels: &[&str]) -> Vec<MenuItem> {
        let mut out = Vec::new();
        for label in labels {
            out.push(MenuItem {
                label: label.to_string(),
                insert: format!("{} ", label),
            });
        }

        out
    }

    fn open(labels: &[&str]) -> Menu {
        Menu::new(items(labels), 3, "f".to_string())
    }

    #[test]
    fn starts_on_the_first_item() {
        let menu = open(&["foo", "fob"]);
        assert_eq!(menu.insert_text(), "foo ");
        assert_eq!(menu.start(), 3);
        assert_eq!(menu.original(), "f");
    }

    #[test]
    fn tab_cycles() {
        let mut menu = open(&["a", "b", "c"]);
        assert_eq!(menu.key(Key::Tab, 80), Step::Select);
        assert_eq!(menu.insert_text(), "b ");
        menu.key(Key::Tab, 80);
        menu.key(Key::Tab, 80);
        assert_eq!(menu.insert_text(), "a ");
        assert_eq!(menu.key(Key::BackTab, 80), Step::Select);
        assert_eq!(menu.insert_text(), "c ");
    }

    #[test]
    fn arrows_move_in_the_grid() {
        // a c
        // b
        let mut menu = open(&["a", "b", "c"]);
        assert_eq!(menu.key(Key::Right, 7), Step::Select);
        assert_eq!(menu.insert_text(), "c ");
        assert_eq!(menu.key(Key::Down, 7), Step::Select);
        assert_eq!(menu.insert_text(), "a ");
        assert_eq!(menu.key(Key::Left, 7), Step::Select);
        assert_eq!(menu.insert_text(), "c ");
    }

    #[test]
    fn other_keys() {
        let mut menu = open(&["a", "b"]);
        assert_eq!(menu.key(Key::Enter, 80), Step::Accept);
        assert_eq!(menu.key(Key::Escape, 80), Step::Cancel);
        assert_eq!(menu.key(Key::Ctrl('g'), 80), Step::Cancel);
        assert_eq!(menu.key(Key::Char('x'), 80), Step::Pass);
        assert_eq!(menu.key(Key::Backspace, 80), Step::Pass);
        assert_eq!(menu.key(Key::Unknown, 80), Step::Stay);
    }

    #[test]
    fn a_single_item_does_not_change() {
        let mut menu = open(&["a"]);
        assert_eq!(menu.key(Key::Tab, 80), Step::Stay);
    }

    #[test]
    fn selected_item_is_highlighted() {
        let mut menu = open(&["a", "b", "c"]);
        menu.key(Key::Tab, 80);
        assert_eq!(menu.rows(80, 24, 1), ["a  \x1b[7mb\x1b[0m  c"]);
    }

    #[test]
    fn the_highlight_covers_the_column() {
        // aaa  c
        // b    d
        let mut menu = open(&["aaa", "b", "c", "d"]);
        menu.key(Key::Tab, 8);
        assert_eq!(menu.rows(8, 24, 1), ["aaa  c", "\x1b[7mb  \x1b[0m  d"]);

        // Also for the last cell of a row.
        menu.key(Key::Right, 8);
        assert_eq!(menu.rows(8, 24, 1), ["aaa  c", "b    \x1b[7md\x1b[0m"]);
    }

    #[test]
    fn rows_are_filled_top_to_bottom() {
        let mut menu = open(&["a", "b", "c"]);
        assert_eq!(menu.rows(7, 24, 1), ["\x1b[7ma\x1b[0m  c", "b"]);
    }

    #[test]
    fn tall_menus_scroll_to_the_selection() {
        let names: Vec<String> = (0..20).map(|i| format!("f{:02}", i)).collect();
        let refs: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
        let mut menu = open(&refs);

        // One column (the screen is 5 wide), and 3 rows fit on 6 rows.
        assert_eq!(menu.rows(5, 6, 1).len(), 3);
        for _ in 0..5 {
            menu.key(Key::Tab, 5);
        }

        let rows = menu.rows(5, 6, 1);
        assert_eq!(rows.len(), 3);
        assert!(rows[2].contains("f05"), "{:?}", rows);

        // Back to the top.
        for _ in 0..15 {
            menu.key(Key::Tab, 5);
        }

        let rows = menu.rows(5, 6, 1);
        assert!(rows[0].contains("f00"), "{:?}", rows);
    }

    #[test]
    fn menu_leaves_room_for_the_line() {
        let mut menu = open(&["aaa", "bbb", "ccc", "ddd"]);
        assert_eq!(menu.rows(5, 3, 1).len(), 2);
        assert_eq!(menu.rows(5, 24, 22).len(), 2);
        assert!(menu.rows(5, 3, 3).is_empty());
    }

    #[test]
    fn widening_the_screen_resets_the_scroll() {
        let mut menu = open(&["a", "b", "c", "d", "e", "f", "g", "h"]);
        for _ in 0..7 {
            menu.key(Key::Tab, 2);
        }

        // One column, scrolled to the end.
        assert_eq!(menu.rows(2, 6, 1).len(), 3);

        // Two rows, both shown.
        let rows = menu.rows(12, 6, 1);
        assert_eq!(rows.len(), 2);
        assert!(rows[0].starts_with('a'), "{:?}", rows);
    }

    #[test]
    fn arranges_in_columns() {
        // Two columns fit in 5, but not three.
        let layout = Layout::new(&items(&["a", "b", "c", "d", "e"]), 6);
        assert_eq!(layout.height, 3);
        assert_eq!(layout.widths, [1, 1]);
        assert_eq!(layout.index_at(0, 1), Some(3));
        assert_eq!(layout.index_at(2, 1), None);
    }

    #[test]
    fn columns_have_their_own_width() {
        // aaa  c
        // b    d
        let layout = Layout::new(&items(&["aaa", "b", "c", "d"]), 8);
        assert_eq!(layout.height, 2);
        assert_eq!(layout.widths, [3, 1]);
    }

    #[test]
    fn one_column_when_names_are_wide() {
        let layout = Layout::new(&items(&["longname1", "longname2"]), 10);
        assert_eq!(layout.height, 2);
    }

    #[test]
    fn names_wider_than_the_screen_are_cut() {
        let layout = Layout::new(&items(&["averyveryverylongname"]), 10);
        assert_eq!(layout.height, 1);
        assert_eq!(layout.max_name, 9);
        assert_eq!(truncate("averyveryverylongname", layout.max_name), "averyvery");
    }

    #[test]
    fn moves_between_items() {
        // a d
        // b e
        // c
        let layout = Layout::new(&items(&["a", "b", "c", "d", "e"]), 6);
        assert_eq!(layout.next(0), 1);
        assert_eq!(layout.next(4), 0);
        assert_eq!(layout.previous(0), 4);
        assert_eq!(layout.right(0), 3);
        assert_eq!(layout.right(3), 0);

        // `c` has nothing to its right.
        assert_eq!(layout.right(2), 2);
        assert_eq!(layout.left(0), 3);
        assert_eq!(layout.left(2), 2);
        assert_eq!(layout.left(4), 1);
    }

    #[test]
    fn truncates_by_width() {
        assert_eq!(truncate("あいう", 5), "あい");
        assert_eq!(truncate("abc", 10), "abc");
    }
}
