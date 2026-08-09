use crate::errors;
use crate::errors::Result;
use std::io;

use crate::fitparsingstate::FitParsingState;
use crate::{parse_fit_message, FitDataMessage, FitFileHeader, FitMessage};

pub struct FitFile {
    max_file_size: usize,
    retain_bytes: bool,
    pub messages: Vec<FitMessage>,
}

impl FitFile {
    pub fn new(max_file_size: usize, retain_bytes: bool) -> Self {
        FitFile {
            max_file_size: max_file_size,
            retain_bytes: retain_bytes,
            messages: vec![],
        }
    }

    /// Parse a FIT file, returning an error rather than panicking on malformed
    /// input.
    ///
    /// `parse` delegates to this; it exists as a distinct name so callers can
    /// be explicit about wanting the non-panicking behaviour. Batch callers
    /// processing many files should prefer it -- a corrupt file yields an `Err`
    /// for that file instead of taking down the process.
    pub fn parse_lenient(&mut self, byte_source: &mut dyn io::Read) -> Result<()> {
        // header is supposed to be 14 bytes. it contains the file length
        let mut header_bytes = std::vec::from_elem(0, 14);
        let got = read_fill(byte_source, &mut header_bytes)
            .map_err(|e| errors::fit_file_io("file header", e))?;
        if got < 14 {
            return Err(errors::fit_file_header_truncated(14, got));
        }

        let file_header = match FitFileHeader::parse(&header_bytes) {
            Ok((_, ffh)) => ffh,
            Err(e) => return Err(errors::fit_file_bad_header(format!("{:?}", e))),
        };

        // Checked before the allocation below, so a corrupt header claiming a
        // 4GB data_size is rejected rather than attempted.
        if file_header.data_size as usize > self.max_file_size {
            return Err(errors::fit_file_too_large(
                self.max_file_size,
                file_header.data_size as usize,
            ));
        }

        let data_size = file_header.data_size as usize;
        // data_size record bytes, plus the 2 trailing CRC bytes
        let mut record_bytes = std::vec::from_elem(0, data_size + 2);
        let mut records_starting_read_position = 0;
        // if the header was only 12 bytes, we need to put 2 back
        if file_header.header_size == 12 {
            record_bytes[0] = header_bytes[12];
            record_bytes[1] = header_bytes[13];
            records_starting_read_position = 2;
        }

        let got = read_fill(byte_source, &mut record_bytes[records_starting_read_position..])
            .map_err(|e| errors::fit_file_io("file records", e))?;

        // The trailing CRC is optional as far as we're concerned (we don't
        // verify it), but every record byte must be present.
        let filled = records_starting_read_position + got;
        if filled < data_size {
            return Err(errors::fit_file_truncated(data_size, filled));
        }
        // Drop any unfilled tail so trailing zeros aren't parsed as messages.
        record_bytes.truncate(filled);

        let mut parsing_state = FitParsingState::new();
        parsing_state.retain_bytes = self.retain_bytes;

        let mut inp = &record_bytes[0..];
        let ps = &mut parsing_state;

        while inp.len() > 2 {
            let (fm, out) = parse_fit_message(inp, ps)?;
            self.messages.push(fm);
            inp = out;
        }

        Ok(())
    }

    pub fn parse(&mut self, byte_source: &mut dyn io::Read) -> Result<()> {
        self.parse_lenient(byte_source)
    }

    pub fn iter<'a>(&'a self) -> IterFitFile<'a> {
        IterFitFile {
            inner: self,
            pos: 0,
            message_names: vec![],
        }
    }

    pub fn iter_message_names<'a>(&'a self, message_names: Vec<&'static str>) -> IterFitFile<'a> {
        IterFitFile {
            inner: self,
            pos: 0,
            message_names: message_names,
        }
    }

    pub fn sport(&self) -> Result<String> {
        for sport_mesg in self.iter_message_names(vec!["Sport"]) {
            if let FitMessage::Data(FitDataMessage::Sport(m)) = sport_mesg {
                return Ok(m.sport.get_single()?.to_string());
            }
        }
        Err(errors::sport_message_not_present())
    }
}

/// Read until `buf` is full or the source hits EOF, returning the number of
/// bytes actually read.
///
/// A single `Read::read` call is permitted to return fewer bytes than
/// requested; that never bites for a plain `File` on Linux but does for a
/// `BufReader`, a socket, or a decompressor, where it would silently truncate
/// the parse.
fn read_fill(src: &mut dyn io::Read, buf: &mut [u8]) -> io::Result<usize> {
    let mut total = 0;
    while total < buf.len() {
        match src.read(&mut buf[total..]) {
            Ok(0) => break,
            Ok(n) => total += n,
            Err(ref e) if e.kind() == io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(e),
        }
    }
    Ok(total)
}

pub struct IterFitFile<'a> {
    inner: &'a FitFile,
    message_names: Vec<&'static str>,
    pos: usize,
}

impl<'a> Iterator for IterFitFile<'a> {
    type Item = &'a FitMessage;

    fn next(&mut self) -> Option<Self::Item> {
        if self.pos >= self.inner.messages.len() {
            None
        } else {
            if self.message_names.is_empty() {
                self.pos += 1;
                self.inner.messages.get(self.pos - 1)
            } else {
                loop {
                    if self.pos >= self.inner.messages.len() {
                        return None;
                    }
                    self.pos += 1;
                    if let Some(m) = self.inner.messages.get(self.pos - 1) {
                        if self.message_names.iter().any(|&x| x == m.message_name()) {
                            return self.inner.messages.get(self.pos - 1);
                        }
                    }
                }
            }
        }
    }
}
