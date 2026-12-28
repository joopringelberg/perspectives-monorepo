//! Messages between windows, this application and the PDR host; see host/frames.mjs.

use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;
use std::{collections::BTreeMap, io::Read};

const MAX_HEADER: usize = 64 * 1024 * 1024;
const MAX_BODY: usize = 1024 * 1024 * 1024;

/// The values stay as they were written: only the fields that this application sets are changed.
#[derive(Deserialize, Serialize)]
pub struct Header {
    pub message: BTreeMap<String, Box<RawValue>>,
    pub binary: Box<RawValue>,
}

pub struct Frame {
    pub header: Header,
    pub body: Vec<u8>,
}

fn raw(value: &impl Serialize) -> Box<RawValue> {
    serde_json::value::to_raw_value(value).expect("the value can be written as JSON")
}

impl Frame {
    pub fn new(kind: &str) -> Self {
        Self {
            header: Header {
                message: BTreeMap::new(),
                binary: raw(&[(); 0]),
            },
            body: Vec::new(),
        }
        .with("type", &kind)
    }

    pub fn with(mut self, name: &str, value: &impl Serialize) -> Self {
        self.header.message.insert(name.into(), raw(value));
        self
    }

    pub fn text(&self, name: &str) -> Option<String> {
        serde_json::from_str(self.header.message.get(name)?.get()).ok()
    }

    pub fn number(&self, name: &str) -> Option<u64> {
        serde_json::from_str(self.header.message.get(name)?.get()).ok()
    }

    pub fn encode(&self) -> Result<Vec<u8>, String> {
        let header = serde_json::to_vec(&self.header).map_err(|error| error.to_string())?;
        if header.len() > MAX_HEADER || self.body.len() > MAX_BODY {
            return Err("The message is too large".into());
        }
        let mut frame = Vec::with_capacity(8 + header.len() + self.body.len());
        frame.extend((header.len() as u32).to_be_bytes());
        frame.extend((self.body.len() as u32).to_be_bytes());
        frame.extend(header);
        frame.extend(&self.body);
        Ok(frame)
    }
}

fn sizes(start: &[u8]) -> Result<(usize, usize), String> {
    let size = |at: usize| u32::from_be_bytes(start[at..at + 4].try_into().unwrap()) as usize;
    if size(0) > MAX_HEADER || size(4) > MAX_BODY {
        return Err("The message is too large".into());
    }
    Ok((size(0), size(4)))
}

fn decode(header: &[u8], body: Vec<u8>) -> Result<Frame, String> {
    let header =
        serde_json::from_slice(header).map_err(|error| format!("Invalid message: {error}"))?;
    Ok(Frame { header, body })
}

/// Reads the next message; None at the end of the stream.
pub fn read_frame(stream: &mut impl Read) -> Result<Option<Frame>, String> {
    let mut start = [0; 8];
    match stream.read(&mut start[..1]) {
        Ok(0) => return Ok(None),
        Ok(_) => {}
        Err(error) => return Err(error.to_string()),
    }
    let mut fill = |buffer: &mut [u8]| stream.read_exact(buffer).map_err(|error| error.to_string());
    fill(&mut start[1..])?;
    let (header_size, body_size) = sizes(&start)?;
    let mut header = vec![0; header_size];
    fill(&mut header)?;
    let mut body = vec![0; body_size];
    fill(&mut body)?;
    decode(&header, body).map(Some)
}

/// Joins the pieces in which a window sends its messages.
#[derive(Default)]
pub struct Assembler {
    buffer: Vec<u8>,
}

impl Assembler {
    pub fn push(&mut self, piece: &[u8]) -> Result<Vec<Frame>, String> {
        self.buffer.extend(piece);
        let mut frames = Vec::new();
        while self.buffer.len() >= 8 {
            let (header, body) = sizes(&self.buffer)?;
            if self.buffer.len() < 8 + header + body {
                break;
            }
            let rest = self.buffer.split_off(8 + header + body);
            let mut frame = std::mem::replace(&mut self.buffer, rest);
            let body = frame.split_off(8 + header);
            frames.push(decode(&frame[8..], body)?);
        }
        Ok(frames)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn example() -> Vec<u8> {
        let header = br#"{"message":{"type":"message","client":"forged","message":{"b":1.50,"a":null}},"binary":[{"path":["message","a"],"length":3}]}"#;
        let mut bytes = Vec::new();
        bytes.extend((header.len() as u32).to_be_bytes());
        bytes.extend(3u32.to_be_bytes());
        bytes.extend(header);
        bytes.extend([0, 255, 10]);
        bytes
    }

    #[test]
    fn pieces_become_messages_whose_content_is_untouched() {
        let stream = [example(), example()].concat();
        for size in [1, 5, 100, stream.len()] {
            let mut assembler = Assembler::default();
            let frames: Vec<Frame> = stream
                .chunks(size)
                .flat_map(|piece| assembler.push(piece).unwrap())
                .collect();
            assert_eq!(frames.len(), 2);
            for frame in frames {
                let frame = frame.with("client", &"main#1");
                assert_eq!(frame.text("client").unwrap(), "main#1");
                assert_eq!(
                    frame.header.message["message"].get(),
                    r#"{"b":1.50,"a":null}"#
                );
                let encoded = frame.encode().unwrap();
                let read = read_frame(&mut encoded.as_slice()).unwrap().unwrap();
                assert_eq!(read.body, [0, 255, 10]);
                assert_eq!(
                    read.header.binary.get(),
                    r#"[{"path":["message","a"],"length":3}]"#
                );
            }
        }
    }

    #[test]
    fn interrupted_oversized_and_invalid_messages_are_errors() {
        assert!(read_frame(&mut [].as_slice()).unwrap().is_none());
        assert!(read_frame(&mut &example()[..50]).is_err());
        assert!(Assembler::default().push(&[255; 8]).is_err());
        assert!(Assembler::default()
            .push(&[0, 0, 0, 1, 0, 0, 0, 0, b'x'])
            .is_err());
    }
}
