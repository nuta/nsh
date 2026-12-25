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

struct Line<'a> {
    tokens: Vec<Token<'a>>,
}

impl Line<'_> {
    /// Splits a line into words, spaces, and symbols.
    fn new(line: &[u8]) -> Line<'_> {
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

        Line { tokens }
    }

    fn weight(&self) -> usize {
        let mut total = 0;
        for token in &self.tokens {
            total += token.weight();
        }

        total
    }

    /// Matches the same tokens in two lines.
    fn align(&self, new: &Line) -> Alignment {
        let mut weights = Vec::with_capacity(self.tokens.len() * new.tokens.len());
        for old_token in &self.tokens {
            for new_token in &new.tokens {
                let is_same = old_token.text == new_token.text;
                weights.push(if is_same { old_token.weight() } else { 0 });
            }
        }

        Alignment::new(&weights, self.tokens.len(), new.tokens.len())
    }

    /// Returns how similar two lines are, in percent.
    fn similarity(&self, new: &Line) -> usize {
        let total = self.weight() + new.weight();
        (self.align(new).weight() * 200)
            .checked_div(total)
            .unwrap_or(0)
    }

    /// Returns the byte ranges of the tokens which are not in `common` (sorted), joining
    /// the ones only separated by spaces.
    fn uncommon_ranges(&self, common: &[usize]) -> Vec<Range<usize>> {
        let mut ranges: Vec<Range<usize>> = Vec::new();
        let mut joinable = false;
        for (i, token) in self.tokens.iter().enumerate() {
            if common.binary_search(&i).is_ok() {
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
}

/// The best way to match items in two lists without crossing each other: the
/// one with the largest total weight.
struct Alignment {
    /// `table[i * width + j]` is the weight for the items from `i` and `j`.
    table: Vec<usize>,
    old_len: usize,
    new_len: usize,
}

impl Alignment {
    /// `weights[i * new_len + j]` is for matching `i` and `j`. They don't match
    /// if it is 0.
    fn new(weights: &[usize], old_len: usize, new_len: usize) -> Alignment {
        let width = new_len + 1;
        let mut table = vec![0; (old_len + 1) * width];
        for i in (0..old_len).rev() {
            for j in (0..new_len).rev() {
                let mut best = table[(i + 1) * width + j].max(table[i * width + j + 1]);
                let weight = weights[i * new_len + j];
                if weight > 0 {
                    best = best.max(table[(i + 1) * width + j + 1] + weight);
                }

                table[i * width + j] = best;
            }
        }

        Alignment {
            table,
            old_len,
            new_len,
        }
    }

    /// Returns the total weight.
    fn weight(&self) -> usize {
        self.table[0]
    }

    /// Returns the matched items, as two lists of the same length.
    fn matches(&self) -> (Vec<usize>, Vec<usize>) {
        let width = self.new_len + 1;
        let mut old = Vec::new();
        let mut new = Vec::new();
        let mut i = 0;
        let mut j = 0;
        while i < self.old_len && j < self.new_len {
            let here = self.table[i * width + j];
            if here == self.table[(i + 1) * width + j] {
                i += 1;
            } else if here == self.table[i * width + j + 1] {
                j += 1;
            } else {
                old.push(i);
                new.push(j);
                i += 1;
                j += 1;
            }
        }

        (old, new)
    }
}

/// Splits lines into tokens. Also returns the number of tokens, plus one for
/// each line.
fn tokenize(text: &Text, range: Range<usize>) -> (Vec<Line<'_>>, usize) {
    let mut lines = Vec::new();
    let mut total = 0;
    for i in range {
        let line = Line::new(text.line(i));
        total += line.tokens.len() + 1;
        lines.push(line);
    }

    (lines, total)
}

/// Pairs up similar lines in a change without crossing each other.
pub fn pair_lines(change: &Change, old: &Text, new: &Text) -> Vec<Pair> {
    let (old_lines, old_total) = tokenize(old, change.old_start..change.old_end);
    let (new_lines, new_total) = tokenize(new, change.new_start..change.new_end);

    // This is how many cells we fill to compare all lines with each other.
    if old_total.saturating_mul(new_total) > MAX_STEPS {
        return Vec::new();
    }

    let mut weights = Vec::new();
    for old_line in &old_lines {
        for new_line in &new_lines {
            let similarity = old_line.similarity(new_line);
            let is_similar = similarity >= MIN_SIMILARITY;
            weights.push(if is_similar { similarity } else { 0 });
        }
    }

    let mut pairs = Vec::new();
    let (old_matches, new_matches) =
        Alignment::new(&weights, old_lines.len(), new_lines.len()).matches();
    for (i, j) in old_matches.into_iter().zip(new_matches) {
        let (old_common, new_common) = old_lines[i].align(&new_lines[j]).matches();
        pairs.push(Pair {
            old: change.old_start + i,
            new: change.new_start + j,
            old_words: old_lines[i].uncommon_ranges(&old_common),
            new_words: new_lines[j].uncommon_ranges(&new_common),
        });
    }

    pairs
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
        assert_eq!(Line::new(b"a\xff\xfeb\n").tokens.len(), 4);
    }
}
