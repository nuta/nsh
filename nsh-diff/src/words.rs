//! Word diff: pairs up similar lines in a change, and finds the words which
//! differ between them.
use std::ops::Range;

use crate::diff::Change;
use crate::text::Text;

/// How similar two lines must be to be a modified line, in percent.
const MIN_SIMILARITY: usize = 50;

/// Give up pairing lines in a change which needs more steps than this.
const MAX_STEPS: usize = 4_000_000;

/// CJK characters start around here. They don't have spaces between words.
const FIRST_CJK_CHAR: char = '\u{2e80}';

/// An old line and the new line it was modified into.
pub struct Pair {
    pub old: usize,
    pub new: usize,
    /// The byte ranges which differ.
    pub old_words: Vec<Range<usize>>,
    pub new_words: Vec<Range<usize>>,
}

#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Word,
    Space,
    Symbol,
}

struct Token<'a> {
    kind: Kind,
    start: usize,
    text: &'a [u8],
}

impl Token<'_> {
    /// How much it matters. Matching spaces alone don't make lines similar.
    fn weight(&self) -> usize {
        match self.kind {
            Kind::Space => 1,
            Kind::Word | Kind::Symbol => self.text.len() * 4,
        }
    }
}

/// Splits a line into words, spaces, and symbols.
fn tokenize(line: &[u8]) -> Vec<Token<'_>> {
    let line = match line.strip_suffix(b"\n") {
        Some(line) => line,
        None => line,
    };

    let mut tokens: Vec<Token> = Vec::new();
    let mut start = 0;
    for chunk in line.utf8_chunks() {
        for c in chunk.valid().chars() {
            let kind = if c.is_whitespace() {
                Kind::Space
            } else if c == '_' || (c.is_alphanumeric() && c < FIRST_CJK_CHAR) {
                Kind::Word
            } else {
                Kind::Symbol
            };

            // Extend the last token if it is the same kind.
            let end = start + c.len_utf8();
            match tokens.last_mut() {
                Some(last) if last.kind == kind && kind != Kind::Symbol => {
                    last.text = &line[last.start..end];
                }
                _ => tokens.push(Token {
                    kind,
                    start,
                    text: &line[start..end],
                }),
            }

            start = end;
        }

        if !chunk.invalid().is_empty() {
            let end = start + chunk.invalid().len();
            tokens.push(Token {
                kind: Kind::Symbol,
                start,
                text: &line[start..end],
            });
            start = end;
        }
    }

    tokens
}

fn total_weight(tokens: &[Token]) -> usize {
    let mut total = 0;
    for token in tokens {
        total += token.weight();
    }

    total
}

/// The heaviest common subsequence of two lines.
struct Common {
    /// `table[i * width + j]` is the weight for `old[i..]` and `new[j..]`.
    table: Vec<usize>,
    width: usize,
}

impl Common {
    fn new(old: &[Token], new: &[Token]) -> Common {
        let width = new.len() + 1;
        let mut table = vec![0; (old.len() + 1) * width];
        for i in (0..old.len()).rev() {
            for j in (0..new.len()).rev() {
                let mut best = table[(i + 1) * width + j].max(table[i * width + j + 1]);
                if old[i].text == new[j].text {
                    best = best.max(table[(i + 1) * width + j + 1] + old[i].weight());
                }

                table[i * width + j] = best;
            }
        }

        Common { table, width }
    }

    /// Returns the byte ranges which are not common, in both lines.
    fn differences(&self, old: &[Token], new: &[Token]) -> (Vec<Range<usize>>, Vec<Range<usize>>) {
        let mut old_common = vec![false; old.len()];
        let mut new_common = vec![false; new.len()];
        let mut i = 0;
        let mut j = 0;
        while i < old.len() && j < new.len() {
            let here = self.table[i * self.width + j];
            if here == self.table[(i + 1) * self.width + j] {
                i += 1;
            } else if here == self.table[i * self.width + j + 1] {
                j += 1;
            } else {
                old_common[i] = true;
                new_common[j] = true;
                i += 1;
                j += 1;
            }
        }

        (
            uncommon_ranges(old, &old_common),
            uncommon_ranges(new, &new_common),
        )
    }
}

/// Collects the tokens which are not common, joining the ones only separated
/// by spaces.
fn uncommon_ranges(tokens: &[Token], common: &[bool]) -> Vec<Range<usize>> {
    let mut ranges: Vec<Range<usize>> = Vec::new();
    let mut joinable = false;
    for (i, token) in tokens.iter().enumerate() {
        if common[i] {
            joinable = joinable && token.kind == Kind::Space;
            continue;
        }

        let end = token.start + token.text.len();
        match ranges.last_mut() {
            Some(last) if joinable => last.end = end,
            _ => ranges.push(token.start..end),
        }

        joinable = true;
    }

    ranges
}

/// Pairs up similar lines in a change without crossing each other.
pub fn pair_lines(change: &Change, old: &Text, new: &Text) -> Vec<Pair> {
    let mut old_lines = Vec::new();
    let mut old_total = 0;
    for i in change.old_start..change.old_end {
        let tokens = tokenize(old.line(i));
        old_total += tokens.len() + 1;
        old_lines.push(tokens);
    }

    let mut new_lines = Vec::new();
    let mut new_total = 0;
    for i in change.new_start..change.new_end {
        let tokens = tokenize(new.line(i));
        new_total += tokens.len() + 1;
        new_lines.push(tokens);
    }

    // This is how many cells we fill to compare all lines with each other.
    if old_total.saturating_mul(new_total) > MAX_STEPS {
        return Vec::new();
    }

    let mut similarities = Vec::new();
    for old_line in &old_lines {
        for new_line in &new_lines {
            similarities.push(similarity(old_line, new_line));
        }
    }

    // Maximize the total similarity: `table[i * width + j]` is the best one
    // for the lines after `i` and `j`.
    let width = new_lines.len() + 1;
    let mut table = vec![0; (old_lines.len() + 1) * width];
    for i in (0..old_lines.len()).rev() {
        for j in (0..new_lines.len()).rev() {
            let mut best = table[(i + 1) * width + j].max(table[i * width + j + 1]);
            let similarity = similarities[i * new_lines.len() + j];
            if similarity >= MIN_SIMILARITY {
                best = best.max(table[(i + 1) * width + j + 1] + similarity);
            }

            table[i * width + j] = best;
        }
    }

    let mut pairs = Vec::new();
    let mut i = 0;
    let mut j = 0;
    while i < old_lines.len() && j < new_lines.len() {
        let here = table[i * width + j];
        if here == table[(i + 1) * width + j] {
            i += 1;
        } else if here == table[i * width + j + 1] {
            j += 1;
        } else {
            let common = Common::new(&old_lines[i], &new_lines[j]);
            let (old_words, new_words) = common.differences(&old_lines[i], &new_lines[j]);
            pairs.push(Pair {
                old: change.old_start + i,
                new: change.new_start + j,
                old_words,
                new_words,
            });
            i += 1;
            j += 1;
        }
    }

    pairs
}

/// Returns how similar two lines are, in percent.
fn similarity(old: &[Token], new: &[Token]) -> usize {
    let total = total_weight(old) + total_weight(new);
    if total == 0 {
        return 0;
    }

    Common::new(old, new).table[0] * 200 / total
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Returns the paired lines and their different words.
    fn pairs(old: &str, new: &str) -> Vec<(usize, usize, Vec<String>, Vec<String>)> {
        let old = Text::new(old.as_bytes().to_vec());
        let new = Text::new(new.as_bytes().to_vec());
        let change = Change {
            old_start: 0,
            old_end: old.len(),
            new_start: 0,
            new_end: new.len(),
        };

        let mut result = Vec::new();
        for pair in pair_lines(&change, &old, &new) {
            let mut old_words = Vec::new();
            for range in pair.old_words {
                old_words.push(String::from_utf8_lossy(&old.line(pair.old)[range]).into_owned());
            }

            let mut new_words = Vec::new();
            for range in pair.new_words {
                new_words.push(String::from_utf8_lossy(&new.line(pair.new)[range]).into_owned());
            }

            result.push((pair.old, pair.new, old_words, new_words));
        }

        result
    }

    fn words(list: &[&str]) -> Vec<String> {
        let mut words = Vec::new();
        for word in list {
            words.push(word.to_string());
        }

        words
    }

    #[test]
    fn finds_different_words() {
        assert_eq!(
            pairs("let x = foo(a);\n", "let x = bar(a);\n"),
            [(0, 0, words(&["foo"]), words(&["bar"]))]
        );
        assert_eq!(
            pairs("call(a, b);\n", "call(a, b, c d);\n"),
            [(0, 0, words(&[]), words(&[", c d"]))]
        );
    }

    #[test]
    fn finds_changed_indentation() {
        assert_eq!(
            pairs("  foo\n", "    foo\n"),
            [(0, 0, words(&["  "]), words(&["    "]))]
        );
    }

    #[test]
    fn does_not_pair_different_lines() {
        assert!(pairs("return x;\n", "while (running) {\n").is_empty());
        assert!(pairs("\n", "\n").is_empty());
    }

    #[test]
    fn pairs_the_most_similar_lines() {
        let old = "alpha(1);\nbeta(2);\n";
        let new = "something_else();\nalpha(9);\nbeta(8);\n";
        assert_eq!(
            pairs(old, new),
            [
                (0, 1, words(&["1"]), words(&["9"])),
                (1, 2, words(&["2"]), words(&["8"])),
            ]
        );
    }

    #[test]
    fn splits_cjk_and_invalid_text() {
        assert_eq!(
            pairs("今日は晴れです\n", "今日は雨です\n"),
            [(0, 0, words(&["晴れ"]), words(&["雨"]))]
        );

        // Do not panic on invalid UTF-8.
        assert_eq!(tokenize(b"a\xff\xfeb\n").len(), 4);
    }
}
