//! Line diff.
//!
//! This is the histogram algorithm: split the files at the longest run of
//! common lines which contains the rarest line, and repeat on both sides. Rare
//! lines (e.g. a function signature) are better anchors than common ones (e.g.
//! `}`), so the result follows the structure of the code.
//!
//! An insertion or a deletion can often slide up or down without changing its
//! meaning. We then move it to where a human would put it, judging by
//! indentation and blank lines.
use std::collections::HashMap;

use crate::text::Text;

/// The end of a chain in `Histogram`.
const NONE: usize = usize::MAX;

/// How many occurrences of a line to try as an anchor. This keeps files with
/// many identical lines from taking quadratic time.
const MAX_CHAIN: usize = 64;

/// How far to look for a non-blank line around a boundary.
const MAX_BLANK_LINES: usize = 20;

/// Lines `old_start..old_end` are replaced with `new_start..new_end`.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Change {
    pub old_start: usize,
    pub old_end: usize,
    pub new_start: usize,
    pub new_end: usize,
}

/// Computes the changes between two files, in order. There is at least one
/// common line between two changes.
pub fn diff(old: &Text, new: &Text) -> Vec<Change> {
    // Give the same number to the same lines.
    let mut ids = HashMap::new();
    let mut old_ids = Vec::new();
    for i in 0..old.len() {
        let next_id = ids.len();
        old_ids.push(*ids.entry(old.line(i)).or_insert(next_id));
    }

    let mut new_ids = Vec::new();
    for i in 0..new.len() {
        let next_id = ids.len();
        new_ids.push(*ids.entry(new.line(i)).or_insert(next_id));
    }

    let histogram = Histogram {
        heads: vec![NONE; ids.len()],
        counts: vec![0; ids.len()],
        nexts: vec![NONE; old_ids.len()],
        old: &old_ids,
        new: &new_ids,
    };

    let mut changes = histogram.run();
    slide_changes(&mut changes, old, new, &old_ids, &new_ids);
    changes
}

struct Histogram<'a> {
    old: &'a [usize],
    new: &'a [usize],
    /// The first position in the old region of each line ID.
    heads: Vec<usize>,
    /// The next position of the same line, for each position in `old`.
    nexts: Vec<usize>,
    /// The number of occurrences in the old region of each line ID.
    counts: Vec<usize>,
}

impl Histogram<'_> {
    fn run(mut self) -> Vec<Change> {
        let mut changes = Vec::new();
        let mut regions = vec![Change {
            old_start: 0,
            old_end: self.old.len(),
            new_start: 0,
            new_end: self.new.len(),
        }];

        // Use our own stack because the recursion may be deep.
        while let Some(region) = regions.pop() {
            let region = self.trim(region);
            let old_empty = region.old_start == region.old_end;
            let new_empty = region.new_start == region.new_end;
            if old_empty && new_empty {
                continue;
            }

            if old_empty || new_empty {
                changes.push(region);
                continue;
            }

            let Some(anchor) = self.find_anchor(&region) else {
                changes.push(region);
                continue;
            };

            // Push the latter half first to visit the regions in order.
            regions.push(Change {
                old_start: anchor.old_end,
                old_end: region.old_end,
                new_start: anchor.new_end,
                new_end: region.new_end,
            });
            regions.push(Change {
                old_start: region.old_start,
                old_end: anchor.old_start,
                new_start: region.new_start,
                new_end: anchor.new_start,
            });
        }

        changes
    }

    /// Removes the common lines at the start and at the end.
    fn trim(&self, mut region: Change) -> Change {
        while region.old_start < region.old_end
            && region.new_start < region.new_end
            && self.old[region.old_start] == self.new[region.new_start]
        {
            region.old_start += 1;
            region.new_start += 1;
        }

        while region.old_start < region.old_end
            && region.new_start < region.new_end
            && self.old[region.old_end - 1] == self.new[region.new_end - 1]
        {
            region.old_end -= 1;
            region.new_end -= 1;
        }

        region
    }

    /// Finds the best run of common lines to split the region at.
    fn find_anchor(&mut self, region: &Change) -> Option<Change> {
        // Index the old lines. Go backwards to have the chains in order.
        for i in (region.old_start..region.old_end).rev() {
            let id = self.old[i];
            self.nexts[i] = self.heads[id];
            self.heads[id] = i;
            self.counts[id] += 1;
        }

        let anchor = self.search_anchor(region);

        // Clear the index for the next region.
        for i in region.old_start..region.old_end {
            let id = self.old[i];
            self.heads[id] = NONE;
            self.counts[id] = 0;
        }

        anchor
    }

    fn search_anchor(&self, region: &Change) -> Option<Change> {
        let mut best: Option<Change> = None;
        let mut best_len = 0;
        let mut best_count = usize::MAX;
        let mut new_pos = region.new_start;
        while new_pos < region.new_end {
            let id = self.new[new_pos];
            let mut next_new_pos = new_pos + 1;

            // Skip lines more common than the best anchor so far.
            if self.counts[id] == 0 || self.counts[id] > best_count {
                new_pos = next_new_pos;
                continue;
            }

            let mut old_pos = self.heads[id];
            for _ in 0..MAX_CHAIN {
                if old_pos == NONE {
                    break;
                }

                let (run, count) = self.extend(region, old_pos, new_pos);
                let len = run.old_end - run.old_start;
                if len > best_len || count < best_count {
                    best = Some(run);
                    best_len = len;
                    best_count = count;
                }

                // The occurrences in this run would give the same run or a
                // part of it.
                next_new_pos = next_new_pos.max(run.new_end);
                while old_pos != NONE && old_pos < run.old_end {
                    old_pos = self.nexts[old_pos];
                }
            }

            new_pos = next_new_pos;
        }

        best
    }

    /// Extends a pair of the same lines in both directions. Returns the run
    /// and the number of occurrences of its rarest line.
    fn extend(&self, region: &Change, old_pos: usize, new_pos: usize) -> (Change, usize) {
        let mut run = Change {
            old_start: old_pos,
            old_end: old_pos + 1,
            new_start: new_pos,
            new_end: new_pos + 1,
        };
        let mut count = self.counts[self.old[old_pos]];

        while run.old_start > region.old_start
            && run.new_start > region.new_start
            && self.old[run.old_start - 1] == self.new[run.new_start - 1]
        {
            run.old_start -= 1;
            run.new_start -= 1;
            count = count.min(self.counts[self.old[run.old_start]]);
        }

        while run.old_end < region.old_end
            && run.new_end < region.new_end
            && self.old[run.old_end] == self.new[run.new_end]
        {
            count = count.min(self.counts[self.old[run.old_end]]);
            run.old_end += 1;
            run.new_end += 1;
        }

        (run, count)
    }
}

/// Moves insertions and deletions to the most natural position.
fn slide_changes(
    changes: &mut [Change],
    old: &Text,
    new: &Text,
    old_ids: &[usize],
    new_ids: &[usize],
) {
    for i in 0..changes.len() {
        let change = changes[i];
        let is_insertion = change.old_start == change.old_end;
        let is_deletion = change.new_start == change.new_end;

        // Look at the side which has the lines, and keep one common line
        // between the neighbors.
        let (text, ids, start, end, lower, upper) = if is_insertion {
            let lower = if i == 0 {
                0
            } else {
                changes[i - 1].new_end + 1
            };
            let upper = match changes.get(i + 1) {
                Some(next) => next.new_start - 1,
                None => new.len(),
            };
            (new, new_ids, change.new_start, change.new_end, lower, upper)
        } else if is_deletion {
            let lower = if i == 0 {
                0
            } else {
                changes[i - 1].old_end + 1
            };
            let upper = match changes.get(i + 1) {
                Some(next) => next.old_start - 1,
                None => old.len(),
            };
            (old, old_ids, change.old_start, change.old_end, lower, upper)
        } else {
            continue;
        };

        // Find the range where it can start.
        let len = end - start;
        let mut first = start;
        while first > lower && ids[first - 1] == ids[first + len - 1] {
            first -= 1;
        }

        let mut last = start;
        while last + len < upper && ids[last] == ids[last + len] {
            last += 1;
        }

        // Pick the best one. Prefer the lower one like git does.
        let mut best = start;
        let mut best_cost = i64::MAX;
        for candidate in first..=last {
            let cost = boundary_cost(text, candidate) + boundary_cost(text, candidate + len);
            if cost <= best_cost {
                best = candidate;
                best_cost = cost;
            }
        }

        // Both sides move by the same number of lines.
        changes[i] = Change {
            old_start: change.old_start + best - start,
            old_end: change.old_end + best - start,
            new_start: change.new_start + best - start,
            new_end: change.new_end + best - start,
        };
    }
}

/// Returns how unnatural it is to split the text before the line `at`.
fn boundary_cost(text: &Text, at: usize) -> i64 {
    // Find the non-blank lines around the boundary.
    let mut next = None;
    for i in at..text.len().min(at + MAX_BLANK_LINES) {
        if !is_blank(text.line(i)) {
            next = Some(text.line(i));
            break;
        }
    }

    let mut prev = None;
    for i in (at.saturating_sub(MAX_BLANK_LINES)..at).rev() {
        if !is_blank(text.line(i)) {
            prev = Some(text.line(i));
            break;
        }
    }

    // The end of the file is a perfect boundary.
    let Some(next) = next else {
        return 0;
    };

    // Outer blocks are better.
    let indent = indent_width(next);
    let mut cost = indent * 4;

    // Do not split a block from its header or from its closing bracket.
    if let Some(prev) = prev {
        let prev_indent = indent_width(prev);
        if indent > prev_indent {
            cost += 6;
        }

        if indent < prev_indent || matches!(next.trim_ascii_start()[0], b'}' | b')' | b']') {
            cost += 3;
        }
    }

    // Blank lines should come at the end of a change, not at the start.
    if at < text.len() && is_blank(text.line(at)) {
        cost += 1;
    }

    if at > 0 && is_blank(text.line(at - 1)) {
        cost -= 2;
    }

    cost
}

fn is_blank(line: &[u8]) -> bool {
    line.trim_ascii().is_empty()
}

fn indent_width(line: &[u8]) -> i64 {
    let mut width = 0;
    for byte in line {
        match byte {
            b' ' => width += 1,
            b'\t' => width += 8 - width % 8,
            _ => break,
        }
    }

    width
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Renders a diff without line numbers.
    fn render(old: &str, new: &str) -> String {
        let old = Text::new(old.as_bytes().to_vec());
        let new = Text::new(new.as_bytes().to_vec());
        let mut out = String::new();
        let mut pos = 0;
        for change in diff(&old, &new) {
            for i in pos..change.old_start {
                out += &format!(" {}", str::from_utf8(old.line(i)).unwrap());
            }

            for i in change.old_start..change.old_end {
                out += &format!("-{}", str::from_utf8(old.line(i)).unwrap());
            }

            for i in change.new_start..change.new_end {
                out += &format!("+{}", str::from_utf8(new.line(i)).unwrap());
            }

            pos = change.old_end;
        }

        for i in pos..old.len() {
            out += &format!(" {}", str::from_utf8(old.line(i)).unwrap());
        }

        out
    }

    #[test]
    fn no_changes() {
        assert_eq!(render("a\nb\n", "a\nb\n"), " a\n b\n");
        assert_eq!(render("", ""), "");
    }

    #[test]
    fn simple_changes() {
        assert_eq!(render("a\nb\nc\n", "a\nx\nc\n"), " a\n-b\n+x\n c\n");
        assert_eq!(render("", "a\n"), "+a\n");
        assert_eq!(render("a\n", ""), "-a\n");
    }

    #[test]
    fn anchors_on_rare_lines() {
        // Myers would match the braces of the different functions.
        let old = "void a() {\n    x();\n}\n\nvoid b() {\n    y();\n}\n";
        let new = "void b() {\n    y();\n}\n\nvoid c() {\n    z();\n}\n";
        assert_eq!(
            render(old, new),
            "-void a() {\n-    x();\n-}\n-\n void b() {\n     y();\n }\n+\n+void c() {\n+    z();\n+}\n"
        );
    }

    #[test]
    fn slides_to_a_whole_function() {
        let old = "fn a() {\n    x();\n}\n\nfn c() {\n    z();\n}\n";
        let new = "fn a() {\n    x();\n}\n\nfn b() {\n    y();\n}\n\nfn c() {\n    z();\n}\n";
        assert_eq!(
            render(old, new),
            " fn a() {\n     x();\n }\n \n+fn b() {\n+    y();\n+}\n+\n fn c() {\n     z();\n }\n"
        );
    }

    #[test]
    fn slides_at_the_end_of_a_file() {
        let old = "fn a() {\n}\n";
        let new = "fn a() {\n}\n\nfn b() {\n}\n";
        assert_eq!(render(old, new), " fn a() {\n }\n+\n+fn b() {\n+}\n");
    }

    #[test]
    fn slides_to_a_whole_block() {
        let old = "for a:\n    x()\nend\n";
        let new = "for a:\n    x()\nfor b:\n    x()\nend\n";
        assert_eq!(
            render(old, new),
            " for a:\n     x()\n+for b:\n+    x()\n end\n"
        );
    }

    #[test]
    fn many_identical_lines() {
        let old = "\n".repeat(3000);
        let new = "\n".repeat(2000) + "a\n" + &"\n".repeat(2000);
        let mut inserted = 0;
        for line in render(&old, &new).lines() {
            if line.starts_with('+') {
                inserted += 1;
            }
        }

        assert_eq!(inserted, 1001);
    }

    #[test]
    fn random_changes_are_consistent() {
        let mut seed: u32 = 1;
        for _ in 0..3000 {
            // Few kinds of lines, to have many ways to match them.
            let mut texts = [String::new(), String::new()];
            for text in &mut texts {
                seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
                for _ in 0..(seed >> 16) % 12 {
                    seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
                    *text += ["a\n", "  b\n", "\n", "}\n"][(seed >> 16) as usize % 4];
                }
            }

            // The common lines must be the same in both files.
            let old = Text::new(texts[0].clone().into_bytes());
            let new = Text::new(texts[1].clone().into_bytes());
            let mut old_pos = 0;
            let mut new_pos = 0;
            for change in diff(&old, &new) {
                assert_eq!(change.old_start - old_pos, change.new_start - new_pos);
                for i in 0..change.old_start - old_pos {
                    assert_eq!(old.line(old_pos + i), new.line(new_pos + i));
                }

                old_pos = change.old_end;
                new_pos = change.new_end;
            }

            assert_eq!(old.len() - old_pos, new.len() - new_pos);
            for i in 0..old.len() - old_pos {
                assert_eq!(old.line(old_pos + i), new.line(new_pos + i));
            }
        }
    }
}
