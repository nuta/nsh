//! Incremental history search (Ctrl-R).
//!
//! The query is typed in the prompt, and the best candidates are listed
//! under it. Matching is fuzzy: the characters of the query must appear in
//! the command in order.
use crate::prompt::history::Entry;
use crate::prompt::history::History;
use crate::prompt::key::Key;
use crate::prompt::menu::truncate;

/// How many candidates are listed.
const MAX_CANDIDATES: usize = 5;

const SELECTED: &str = "\x1b[7m";
const CYAN: &str = "\x1b[36m";
const BOLD: &str = "\x1b[1m";
const RESET: &str = "\x1b[0m";

/// What a key press did to the search.
#[derive(Debug, PartialEq)]
pub enum Step {
    Stay,
    /// Close the search, and put the selected command in the line.
    Accept,
    /// Close the search, and leave the line as it was.
    Cancel,
    /// Like `Accept`, and handle the key as usual.
    Pass,
}

pub struct Search {
    query: String,
    /// Only the commands run in `cwd` are searched.
    same_dir: bool,
    cwd: Vec<u8>,
    /// The candidates, the best first.
    found: Vec<Entry>,
    selected: usize,
}

impl Search {
    pub fn new(history: &History, cwd: &[u8]) -> Search {
        let mut search = Search {
            query: String::new(),
            same_dir: false,
            cwd: cwd.to_vec(),
            found: Vec::new(),
            selected: 0,
        };

        search.refresh(history);
        search
    }

    /// Handles a key press.
    pub fn key(&mut self, key: Key, history: &History) -> Step {
        match key {
            Key::Char(c) => self.query.push(c),
            Key::Backspace | Key::Ctrl('h') => {
                self.query.pop();
            }
            Key::Ctrl('u') => self.query.clear(),
            Key::Ctrl('r') => self.same_dir = !self.same_dir,
            Key::Down | Key::Ctrl('n') => {
                if self.selected + 1 < self.found.len() {
                    self.selected += 1;
                }

                return Step::Stay;
            }
            Key::Up | Key::BackTab | Key::Ctrl('p') => {
                self.selected = self.selected.saturating_sub(1);
                return Step::Stay;
            }
            // Neither runs the command: it is only put in the line.
            Key::Enter | Key::Tab => return Step::Accept,
            // Ctrl-D must not put a candidate in the line, or it could not end the input.
            Key::Escape | Key::Ctrl('g') | Key::Ctrl('d') => return Step::Cancel,
            // A pasted text goes into the query.
            Key::Unknown | Key::PasteStart | Key::PasteEnd => return Step::Stay,
            _ => return Step::Pass,
        }

        self.refresh(history);
        Step::Stay
    }

    /// Returns the prompt to show instead of the usual one, ending with
    /// the query in bold.
    pub fn prompt(&self) -> Vec<u8> {
        let mut label = "history (^R to change the scope)";
        if self.same_dir {
            label = "history (same dir)";
        }

        format!("{}[{}]{}: {}{}{}", CYAN, label, RESET, BOLD, self.query, RESET).into_bytes()
    }

    /// Returns the selected entry, if any matches.
    pub fn selected(&self) -> Option<&Entry> {
        self.found.get(self.selected)
    }

    /// Returns the rows to draw under the line: the candidates.
    pub fn rows(&self, columns: usize) -> Vec<String> {
        // Leave the last column empty so that rows never wrap.
        let usable = columns.saturating_sub(1);
        let mut rows = Vec::new();
        for (i, entry) in self.found.iter().enumerate() {
            let command = String::from_utf8_lossy(&entry.command);
            let text = truncate(&command, usable);
            if i == self.selected {
                rows.push(format!("{}{}{}", SELECTED, text, RESET));
            } else {
                rows.push(text);
            }
        }

        rows
    }

    /// Finds the candidates again after the query or the scope changed.
    fn refresh(&mut self, history: &History) {
        let query = self.query.to_lowercase();
        let entries = history.entries();

        // Keep the best candidates in order, looking at the newest first so
        // that an equally good older one never takes the place of a newer.
        let mut best: Vec<(i64, usize)> = Vec::new();
        for index in (0..entries.len()).rev() {
            let entry = &entries[index];
            if !entry.is_single_line() || (self.same_dir && entry.cwd != self.cwd) {
                continue;
            }

            let Some(score) = score(query.as_bytes(), &entry.command) else {
                continue;
            };

            // A better candidate or room is needed.
            let beaten = best.len() == MAX_CANDIDATES && score <= best[best.len() - 1].0;
            if beaten || has_command(&best, entries, &entry.command) {
                continue;
            }

            let mut at = best.len();
            while at > 0 && best[at - 1].0 < score {
                at -= 1;
            }

            best.insert(at, (score, index));
            best.truncate(MAX_CANDIDATES);
        }

        self.found.clear();
        for (_, index) in best {
            self.found.push(entries[index].clone());
        }

        self.selected = 0;
    }

}

/// Returns true if one of the candidates is `command`.
fn has_command(best: &[(i64, usize)], entries: &[Entry], command: &[u8]) -> bool {
    for (_, index) in best {
        if entries[*index].command == command {
            return true;
        }
    }

    false
}

/// Returns how well `query` (in lower case) matches `text`, or None if
/// it doesn't. Matches in a row and at the start of words score higher.
fn score(query: &[u8], text: &[u8]) -> Option<i64> {
    if query.is_empty() {
        return Some(0);
    }

    let mut score = 0;
    let mut next = 0;
    let mut first = 0;
    let mut last = 0;
    for (i, byte) in text.iter().enumerate() {
        if byte.to_ascii_lowercase() != query[next] {
            continue;
        }

        score += 1;
        if next > 0 && last + 1 == i {
            score += 4;
        }

        if i == 0 || !text[i - 1].is_ascii_alphanumeric() {
            score += 3;
        }

        if next == 0 {
            first = i;
        }

        last = i;
        next += 1;
        if next == query.len() {
            // Matches far apart are worse than close ones.
            return Some(score - (last - first + 1 - query.len()) as i64);
        }
    }

    None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn history(items: &[(&str, &str)]) -> History {
        let mut history = History::new(None);
        for (command, cwd) in items {
            history.add(Entry {
                time: 0,
                duration_ms: 0,
                exit: 0,
                cwd: cwd.as_bytes().to_vec(),
                command: command.as_bytes().to_vec(),
            });
        }

        history
    }

    fn commands(search: &Search) -> Vec<String> {
        let mut out = Vec::new();
        for entry in &search.found {
            out.push(String::from_utf8_lossy(&entry.command).into_owned());
        }

        out
    }

    fn type_text(search: &mut Search, history: &History, text: &str) {
        for c in text.chars() {
            search.key(Key::Char(c), history);
        }
    }

    #[test]
    fn characters_must_appear_in_order() {
        assert!(score(b"gco", b"git checkout").is_some());
        assert!(score(b"ogc", b"git checkout").is_none());
        assert!(score(b"", b"anything").is_some());
    }

    #[test]
    fn matches_in_a_row_and_at_word_starts_win() {
        assert!(score(b"ls", b"ls -l") > score(b"ls", b"false -s"));
        assert!(score(b"co", b"git commit") > score(b"co", b"xxcxo"));
    }

    #[test]
    fn matching_ignores_case() {
        let h = history(&[("Make Test", "/")]);
        let mut search = Search::new(&h, b"/");
        type_text(&mut search, &h, "MAKE");
        assert_eq!(commands(&search), ["Make Test"]);
    }

    #[test]
    fn without_a_query_the_newest_come_first() {
        let h = history(&[("a", "/"), ("b", "/"), ("c", "/")]);
        let search = Search::new(&h, b"/");
        assert_eq!(commands(&search), ["c", "b", "a"]);
    }

    #[test]
    fn repeated_commands_are_listed_once() {
        let h = history(&[("ls", "/a"), ("pwd", "/a"), ("ls", "/b")]);
        let search = Search::new(&h, b"/");
        assert_eq!(commands(&search), ["ls", "pwd"]);
        assert_eq!(search.found[0].cwd, b"/b");
    }

    #[test]
    fn only_a_few_candidates_are_kept() {
        let mut items = Vec::new();
        for _ in 0..10 {
            items.push(("x", "/"));
        }

        let h = history(&items);
        assert_eq!(Search::new(&h, b"/").found.len(), 1);

        let names = ["a", "b", "c", "d", "e", "f", "g", "h"];
        let mut items = Vec::new();
        for name in names {
            items.push((name, "/"));
        }

        let h = history(&items);
        let search = Search::new(&h, b"/");
        assert_eq!(commands(&search), ["h", "g", "f", "e", "d"]);
    }

    #[test]
    fn ctrl_r_changes_the_scope() {
        let h = history(&[
            ("elsewhere", "/other"),
            ("here", "/here"),
            ("ours", "/here"),
        ]);
        let mut search = Search::new(&h, b"/here");
        assert_eq!(search.found.len(), 3);

        search.key(Key::Ctrl('r'), &h);
        assert_eq!(commands(&search), ["ours", "here"]);
        assert_eq!(search.prompt(), b"\x1b[36m[history (same dir)]\x1b[0m: \x1b[1m\x1b[0m");

        search.key(Key::Ctrl('r'), &h);
        assert_eq!(search.found.len(), 3);
    }

    #[test]
    fn arrows_move_the_selection() {
        let h = history(&[("a", "/"), ("b", "/")]);
        let mut search = Search::new(&h, b"/");
        assert_eq!(search.selected().unwrap().command, b"b");
        search.key(Key::Down, &h);
        assert_eq!(search.selected().unwrap().command, b"a");
        search.key(Key::Down, &h);
        assert_eq!(search.selected().unwrap().command, b"a");
        search.key(Key::Up, &h);
        assert_eq!(search.selected().unwrap().command, b"b");
    }

    #[test]
    fn typing_resets_the_selection() {
        let h = history(&[("ab", "/"), ("ac", "/")]);
        let mut search = Search::new(&h, b"/");
        search.key(Key::Down, &h);
        type_text(&mut search, &h, "a");
        assert_eq!(search.selected, 0);
        search.key(Key::Backspace, &h);
        assert_eq!(search.query, "");
    }

    #[test]
    fn keys_close_the_search() {
        let h = history(&[("a", "/")]);
        let mut search = Search::new(&h, b"/");
        assert_eq!(search.key(Key::Enter, &h), Step::Accept);
        assert_eq!(search.key(Key::Tab, &h), Step::Accept);
        assert_eq!(search.key(Key::Escape, &h), Step::Cancel);
        assert_eq!(search.key(Key::Left, &h), Step::Pass);
        assert_eq!(search.key(Key::Ctrl('d'), &h), Step::Cancel);
        assert_eq!(search.key(Key::PasteStart, &h), Step::Stay);
    }

    #[test]
    fn multi_line_commands_are_not_offered() {
        let h = history(&[("if x\nthen y\nfi", "/")]);
        assert!(Search::new(&h, b"/").found.is_empty());
    }

    #[test]
    fn rows_fit_the_screen() {
        let h = history(&[("echo hello world, long", "/")]);
        let search = Search::new(&h, b"/");
        let rows = search.rows(10);
        assert_eq!(rows.len(), 1);
        assert!(rows[0].contains("echo hell"));
        assert!(!rows[0].contains("echo hello"));
        assert!(!rows[0].contains("world"));
    }
}
