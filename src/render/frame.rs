// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! CPU-readable rendered frames and shared image export.
//!
//! [`Frame`] is the renderer-independent result: colours for display and a
//! 16-bit province ID buffer for picking.  The software backend fills it
//! directly.  A GPU backend can fill the same type for offscreen export and
//! picking without depending on the software renderer.  BMP output is a shared
//! output helper used by [`crate::scenario::Scenario`], not part of a backend.

use std::fmt;
use std::io;
use std::path::{Path, PathBuf};

use crate::campaign::Rgb;
use crate::map::{EMPTY_PROVINCE_ID, ProvinceId};

/// Largest accepted frame side.  Keeps accidental 30,000-pixel requests cheap.
pub const MAX_FRAME_SIDE: u32 = 8192;

/// Largest accepted frame, in pixels (enough for 4096x4096 or 8192x2048).
pub const MAX_FRAME_PIXELS: usize = 16 * 1024 * 1024;

/// Why a frame could not be rendered, encoded or saved.
#[derive(Debug)]
pub enum FrameError {
    ZeroSize,
    TooLarge { width: u32, height: u32 },
    Io { path: PathBuf, source: io::Error },
}

impl fmt::Display for FrameError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ZeroSize => {
                formatter.write_str("frame width and height must be greater than zero")
            }
            Self::TooLarge { width, height } => write!(
                formatter,
                "frame {width}x{height} is too large (maximum side {MAX_FRAME_SIDE}, maximum {MAX_FRAME_PIXELS} pixels)"
            ),
            Self::Io { path, source } => {
                write!(formatter, "could not write {}: {source}", path.display())
            }
        }
    }
}

impl std::error::Error for FrameError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io { source, .. } => Some(source),
            _ => None,
        }
    }
}

/// A rendered map: colours for display and the province ID buffer for picking.
#[derive(Debug, Clone)]
pub struct Frame {
    pub width: u32,
    pub height: u32,
    pub(crate) pixels: Vec<Rgb>,
    pub(crate) ids: Vec<u16>,
}

impl Frame {
    /// The colour at pixel `(x, y)`, with `(0, 0)` at the top left.
    pub fn pixel(&self, x: u32, y: u32) -> Option<Rgb> {
        if x >= self.width || y >= self.height {
            return None;
        }
        self.pixels
            .get(y as usize * self.width as usize + x as usize)
            .copied()
    }

    /// The province under pixel `(x, y)`, or `None` for letterbox and gaps.
    pub fn province_at(&self, x: u32, y: u32) -> Option<ProvinceId> {
        if x >= self.width || y >= self.height {
            return None;
        }
        let id = self.ids[y as usize * self.width as usize + x as usize];
        (id != EMPTY_PROVINCE_ID).then_some(ProvinceId(id))
    }

    /// Row-major colours, top row first.
    pub fn pixels(&self) -> &[Rgb] {
        &self.pixels
    }

    #[cfg(test)]
    pub(crate) fn solid(width: u32, height: u32, color: Rgb) -> Self {
        let count = width as usize * height as usize;
        Self {
            width,
            height,
            pixels: vec![color; count],
            ids: vec![EMPTY_PROVINCE_ID; count],
        }
    }
}

/// Encode a frame as an uncompressed 24-bit Windows BMP (top row stored last).
pub fn encode_bmp(frame: &Frame) -> Result<Vec<u8>, FrameError> {
    let row_bytes = frame.width as usize * 3;
    let stride = (row_bytes + 3) & !3;
    let pixel_bytes = stride
        .checked_mul(frame.height as usize)
        .ok_or(FrameError::TooLarge {
            width: frame.width,
            height: frame.height,
        })?;
    let file_bytes = 54usize
        .checked_add(pixel_bytes)
        .ok_or(FrameError::TooLarge {
            width: frame.width,
            height: frame.height,
        })?;

    let file_size = u32::try_from(file_bytes).map_err(|_| FrameError::TooLarge {
        width: frame.width,
        height: frame.height,
    })?;

    let mut out = Vec::with_capacity(file_bytes);
    // BITMAPFILEHEADER (14 bytes)
    out.extend_from_slice(b"BM");
    out.extend_from_slice(&file_size.to_le_bytes());
    out.extend_from_slice(&0u32.to_le_bytes());
    out.extend_from_slice(&54u32.to_le_bytes());
    // BITMAPINFOHEADER (40 bytes)
    out.extend_from_slice(&40u32.to_le_bytes());
    out.extend_from_slice(&(frame.width as i32).to_le_bytes());
    out.extend_from_slice(&(frame.height as i32).to_le_bytes());
    out.extend_from_slice(&1u16.to_le_bytes());
    out.extend_from_slice(&24u16.to_le_bytes());
    out.extend_from_slice(&0u32.to_le_bytes());
    out.extend_from_slice(&(pixel_bytes as u32).to_le_bytes());
    out.extend_from_slice(&2835i32.to_le_bytes());
    out.extend_from_slice(&2835i32.to_le_bytes());
    out.extend_from_slice(&0u32.to_le_bytes());
    out.extend_from_slice(&0u32.to_le_bytes());

    let padding = stride - row_bytes;
    for y in (0..frame.height as usize).rev() {
        let row = &frame.pixels[y * frame.width as usize..(y + 1) * frame.width as usize];
        for pixel in row {
            out.push(pixel.b);
            out.push(pixel.g);
            out.push(pixel.r);
        }
        out.resize(out.len() + padding, 0);
    }

    Ok(out)
}

/// Write a frame to a `.bmp` file.
pub fn write_bmp(frame: &Frame, path: &Path) -> Result<(), FrameError> {
    let bytes = encode_bmp(frame)?;
    std::fs::write(path, bytes).map_err(|source| FrameError::Io {
        path: path.to_path_buf(),
        source,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn encodes_a_valid_24_bit_bmp() {
        let frame = Frame::solid(3, 2, Rgb::new(1, 2, 3));
        let bytes = encode_bmp(&frame).unwrap();

        assert_eq!(&bytes[0..2], b"BM");
        assert_eq!(
            u32::from_le_bytes(bytes[2..6].try_into().unwrap()) as usize,
            bytes.len()
        );
        assert_eq!(u32::from_le_bytes(bytes[10..14].try_into().unwrap()), 54);
        assert_eq!(i32::from_le_bytes(bytes[18..22].try_into().unwrap()), 3);
        assert_eq!(i32::from_le_bytes(bytes[22..26].try_into().unwrap()), 2);
        assert_eq!(u16::from_le_bytes(bytes[26..28].try_into().unwrap()), 1);
        assert_eq!(u16::from_le_bytes(bytes[28..30].try_into().unwrap()), 24);
        // 3 bytes per pixel at width 3 needs one padding byte per row.
        assert_eq!(bytes.len(), 54 + 2 * 12);
    }

    #[test]
    fn write_error_includes_the_path() {
        let frame = Frame::solid(2, 2, Rgb::new(1, 2, 3));
        let path = std::env::temp_dir()
            .join(format!("kortr-missing-parent-{}", std::process::id()))
            .join("frame.bmp");
        let error = write_bmp(&frame, &path).unwrap_err();
        let message = error.to_string();
        assert!(message.contains(&path.display().to_string()), "{message}");
    }
}
