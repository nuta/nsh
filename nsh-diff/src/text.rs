//! A file content split into lines.

pub struct Text {
    bytes: Vec<u8>,
    /// The end offset of each line, including its newline.
    ends: Vec<usize>,
}

impl Text {
    pub fn new(bytes: Vec<u8>) -> Text {
        let mut ends = Vec::new();
        for (i, byte) in bytes.iter().enumerate() {
            if *byte == b'\n' {
                ends.push(i + 1);
            }
        }

        // The last line may lack a newline.
        if !bytes.is_empty() && !bytes.ends_with(b"\n") {
            ends.push(bytes.len());
        }

        Text { bytes, ends }
    }

    pub fn len(&self) -> usize {
        self.ends.len()
    }

    /// Returns a line with its newline, if it has one.
    pub fn line(&self, index: usize) -> &[u8] {
        let start = if index == 0 { 0 } else { self.ends[index - 1] };
        &self.bytes[start..self.ends[index]]
    }

    pub fn is_blank(&self, index: usize) -> bool {
        self.line(index).trim_ascii().is_empty()
    }

    /// Returns the width of the spaces at the start of a line.
    pub fn indent(&self, index: usize) -> i64 {
        let mut width = 0;
        for byte in self.line(index) {
            match byte {
                b' ' => width += 1,
                b'\t' => width += 8 - width % 8,
                _ => break,
            }
        }

        width
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn splits_lines() {
        assert_eq!(Text::new(b"".to_vec()).len(), 0);

        let text = Text::new(b"a\n\nb".to_vec());
        assert_eq!(text.len(), 3);
        assert_eq!(text.line(0), b"a\n");
        assert_eq!(text.line(1), b"\n");
        assert_eq!(text.line(2), b"b");
    }
}
