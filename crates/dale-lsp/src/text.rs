//! Positions and file names: byte offsets of the front end against the line and UTF-16 column
//! positions of the protocol, and `file:` URIs against paths.

use std::path::{Path, PathBuf};
use std::str::FromStr;

use lsp_types::{Position, Range, Uri};

/// The starts of the lines of a text, to turn byte offsets into positions and back.
pub struct LineIndex<'a> {
    text: &'a str,
    starts: Vec<usize>,
}

impl<'a> LineIndex<'a> {
    pub fn new(text: &'a str) -> Self {
        let mut starts = vec![0];
        starts.extend(text.match_indices('\n').map(|(i, _)| i + 1));
        Self { text, starts }
    }

    /// The position of a byte offset; the column counts UTF-16 code units, as the protocol does.
    pub fn position(&self, offset: usize) -> Position {
        let mut offset = offset.min(self.text.len());
        while !self.text.is_char_boundary(offset) {
            offset -= 1;
        }
        let line = self.starts.partition_point(|&s| s <= offset) - 1;
        let start = self.starts[line];
        let character = self.text[start..offset]
            .chars()
            .map(char::len_utf16)
            .sum::<usize>();
        Position::new(line as u32, character as u32)
    }

    pub fn range(&self, start: usize, end: usize) -> Range {
        Range::new(self.position(start), self.position(end.max(start)))
    }

    /// The byte offset of a position. A column past the end of its line is the end of the line;
    /// a line past the end of the text is the end of the text.
    pub fn offset(&self, pos: Position) -> usize {
        let Some(&start) = self.starts.get(pos.line as usize) else {
            return self.text.len();
        };
        let end = self
            .starts
            .get(pos.line as usize + 1)
            .map_or(self.text.len(), |e| e - 1);
        let mut units = 0;
        for (i, c) in self.text[start..end].char_indices() {
            if units >= pos.character as usize {
                return start + i;
            }
            units += c.len_utf16();
        }
        end
    }
}

/// The path of a `file:` URI.
pub fn uri_to_path(uri: &Uri) -> Option<PathBuf> {
    let rest = uri.as_str().strip_prefix("file://")?;
    // `file://host/path`: the host is ignored.
    let path = &rest[rest.find('/')?..];
    let path = path.split(['?', '#']).next().unwrap_or(path);
    let decoded = percent_decode(path)?;
    // `/c:/dir` on Windows
    let bytes = decoded.as_bytes();
    if cfg!(windows) && bytes.len() >= 3 && bytes[0] == b'/' && bytes[2] == b':' {
        return Some(PathBuf::from(&decoded[1..]));
    }
    Some(PathBuf::from(decoded))
}

/// The `file:` URI of an absolute path.
pub fn path_to_uri(path: &Path) -> Option<Uri> {
    let s = path.to_str()?.replace('\\', "/");
    let mut out = String::from("file://");
    if !s.starts_with('/') {
        out.push('/');
    }
    for b in s.bytes() {
        if b.is_ascii_alphanumeric() || b"-._~/".contains(&b) {
            out.push(b as char);
        } else {
            out.push_str(&format!("%{b:02X}"));
        }
    }
    Uri::from_str(&out).ok()
}

fn percent_decode(s: &str) -> Option<String> {
    let bytes = s.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%' {
            let hex = s.get(i + 1..i + 3)?;
            out.push(u8::from_str_radix(hex, 16).ok()?);
            i += 3;
        } else {
            out.push(bytes[i]);
            i += 1;
        }
    }
    String::from_utf8(out).ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn positions_count_utf16_units() {
        // `é` is 2 bytes and 1 unit, `𝔽` is 4 bytes and 2 units.
        let text = "ab\ncé𝔽x\n";
        let idx = LineIndex::new(text);
        assert_eq!(Position::new(0, 0), idx.position(0));
        assert_eq!(Position::new(1, 0), idx.position(3));
        let x = text.find('x').unwrap();
        assert_eq!(Position::new(1, 4), idx.position(x));
        assert_eq!(x, idx.offset(Position::new(1, 4)));
        // Past the end of the line.
        assert_eq!(x + 1, idx.offset(Position::new(1, 40)));
        assert_eq!(text.len(), idx.offset(Position::new(9, 0)));
        // Inside a character: the start of it.
        assert_eq!(
            Position::new(1, 2),
            idx.position(text.find('𝔽').unwrap() + 1)
        );
    }

    #[test]
    fn uris_and_paths() {
        let p = Path::new("/home/u/My Theories/a+b.dale");
        let uri = path_to_uri(p).unwrap();
        assert_eq!("file:///home/u/My%20Theories/a%2Bb.dale", uri.as_str());
        assert_eq!(Some(p.to_path_buf()), uri_to_path(&uri));
        let vscode = Uri::from_str("file:///home/u/x%C3%A9.dale").unwrap();
        assert_eq!(Some(PathBuf::from("/home/u/xé.dale")), uri_to_path(&vscode));
        assert_eq!(
            None,
            uri_to_path(&Uri::from_str("untitled:Untitled-1").unwrap())
        );
    }
}
