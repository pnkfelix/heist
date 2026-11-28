//! heist-image: an image as the bytes that show it in a terminal.
//!
//!     heist-image show ROW COLUMN ROWS COLUMNS FILE
//!         FILE fitted, its shape kept, in the rectangle of cells whose
//!         first is ROW, COLUMN (from 0) and which is ROWS by COLUMNS,
//!         and centred there: what to write to the terminal. FILE `-`:
//!         the image is on the standard input, as the base64 of its file
//!         (an image literal's text)
//!     heist-image clear
//!         what takes away images shown before, where clearing the
//!         screen's text does not (kitty's); else nothing
//!     heist-image protocol
//!         the name of the way it would show one
//!
//! An SVG image is drawn here (resvg), at the size it is shown at, and then
//! shown as any other: a terminal has no way of its own with one.
//!
//! The ways, best first (ratatui-image's ladder): `kitty` (the terminal is
//! given the PNG), `iterm2` (the file as it is), `sixel` (pixels, of a
//! palette of 216), `halfblocks` (text: a cell is two pixels, `▀` in two
//! colours). Which one is the environment's to say:
//!   HEIST_IMAGES    one of those names, or `none`: that one
//!   else            kitty where KITTY_WINDOW_ID is set, or TERM or
//!                   TERM_PROGRAM names kitty, ghostty or WezTerm; iterm2
//!                   where TERM_PROGRAM is iTerm.app or LC_TERMINAL is
//!                   iTerm2; sixel where TERM names sixel, foot or mlterm;
//!                   else halfblocks
//! A terminal is not asked what it can do (no escape sequence is sent and
//! waited for): one that draws sixels and does not say so in TERM needs
//! HEIST_IMAGES=sixel.
//!
//! A cell's size in pixels, which fitting needs, is the terminal's
//! (TIOCGWINSZ on the device HEIST_TTY names, which bin/heist-edit sets);
//! 10 by 20 if it does not say.
//!
//! It exits 0 having written the bytes, 1 with a message if it could not.

use image::{imageops::FilterType, DynamicImage, GenericImageView, ImageFormat};
use std::io::Write;

#[derive(Clone, Copy, PartialEq, Debug)]
enum Protocol {
    Kitty,
    Iterm2,
    Sixel,
    Halfblocks,
    None,
}

fn env(name: &str) -> String {
    std::env::var(name).unwrap_or_default()
}

fn protocol() -> Protocol {
    match env("HEIST_IMAGES").as_str() {
        "kitty" => return Protocol::Kitty,
        "iterm2" => return Protocol::Iterm2,
        "sixel" => return Protocol::Sixel,
        "halfblocks" => return Protocol::Halfblocks,
        "none" => return Protocol::None,
        _ => {}
    }
    let term = env("TERM").to_lowercase();
    let program = env("TERM_PROGRAM").to_lowercase();
    if !env("KITTY_WINDOW_ID").is_empty()
        || term.contains("kitty")
        || term.contains("ghostty")
        || program.contains("ghostty")
        || program.contains("wezterm")
    {
        Protocol::Kitty
    } else if program == "iterm.app" || env("LC_TERMINAL") == "iTerm2" {
        Protocol::Iterm2
    } else if term.contains("sixel") || term.starts_with("foot") || term.contains("mlterm") {
        Protocol::Sixel
    } else {
        Protocol::Halfblocks
    }
}

/// A cell's width and height in pixels: the terminal's, if HEIST_TTY names it and it says.
fn cell_size() -> (u32, u32) {
    let tty = env("HEIST_TTY");
    if !tty.is_empty() {
        if let Ok(f) = std::fs::File::open(&tty) {
            use std::os::unix::io::AsRawFd;
            let mut ws: libc::winsize = unsafe { std::mem::zeroed() };
            let ok = unsafe { libc::ioctl(f.as_raw_fd(), libc::TIOCGWINSZ, &mut ws) } == 0;
            if ok && ws.ws_col > 0 && ws.ws_row > 0 && ws.ws_xpixel > 0 && ws.ws_ypixel > 0 {
                let (w, h) = (ws.ws_xpixel as u32 / ws.ws_col as u32, ws.ws_ypixel as u32 / ws.ws_row as u32);
                if w > 0 && h > 0 {
                    return (w, h);
                }
            }
        }
    }
    (10, 20)
}

fn base64(data: &[u8]) -> String {
    const A: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(data.len() * 4 / 3 + 4);
    for chunk in data.chunks(3) {
        let v = (chunk[0] as u32) << 16 | (*chunk.get(1).unwrap_or(&0) as u32) << 8 | *chunk.get(2).unwrap_or(&0) as u32;
        out.push(A[(v >> 18) as usize & 63] as char);
        out.push(A[(v >> 12) as usize & 63] as char);
        out.push(if chunk.len() > 1 { A[(v >> 6) as usize & 63] as char } else { '=' });
        out.push(if chunk.len() > 2 { A[v as usize & 63] as char } else { '=' });
    }
    out
}

/// Whether `bytes` are an SVG image: an `<svg` element among their first 4096.
fn is_svg(bytes: &[u8]) -> bool {
    let head = &bytes[..bytes.len().min(4096)];
    head.windows(4).position(|w| w == b"<svg").is_some_and(|at| head.get(at + 4).is_some_and(|c| b" >\n\t\r".contains(c)))
}

/// The bytes base64 `text` says: what is no digit of it is passed over.
fn unbase64(text: &str) -> Vec<u8> {
    let mut out = Vec::with_capacity(text.len() * 3 / 4);
    let (mut v, mut k) = (0u32, 0);
    for c in text.bytes() {
        let d = match c {
            b'A'..=b'Z' => c - b'A',
            b'a'..=b'z' => c - b'a' + 26,
            b'0'..=b'9' => c - b'0' + 52,
            b'+' | b'-' => 62,
            b'/' | b'_' => 63,
            _ => continue,
        };
        v = v << 6 | d as u32;
        k += 1;
        if k == 4 {
            out.extend_from_slice(&[(v >> 16) as u8, (v >> 8) as u8, v as u8]);
            v = 0;
            k = 0;
        }
    }
    match k {
        2 => out.push((v >> 4) as u8),
        3 => out.extend_from_slice(&[(v >> 10) as u8, (v >> 2) as u8]),
        _ => {}
    }
    out
}

/// Where an image of `w` by `h` pixels goes in a rectangle of `rows` by `columns` cells, each `cw` by `ch`
/// pixels: the cells it covers (rows, columns), the pixels it is drawn at, and how far in from the
/// rectangle's corner (rows, columns) centres it.
struct Fit {
    rows: u32,
    columns: u32,
    width: u32,
    height: u32,
    down: u32,
    right: u32,
}

fn fit(w: u32, h: u32, rows: u32, columns: u32, cw: u32, ch: u32) -> Fit {
    let (aw, ah) = ((columns * cw) as f64, (rows * ch) as f64);
    let scale = (aw / w as f64).min(ah / h as f64);
    let (tw, th) = ((w as f64 * scale).round().max(1.0), (h as f64 * scale).round().max(1.0));
    let c = ((tw / cw as f64).ceil() as u32).clamp(1, columns);
    let r = ((th / ch as f64).ceil() as u32).clamp(1, rows);
    Fit { rows: r, columns: c, width: tw as u32, height: th as u32, down: (rows - r) / 2, right: (columns - c) / 2 }
}

fn move_to(out: &mut Vec<u8>, row: u32, column: u32) {
    write!(out, "\x1b[{};{}H", row + 1, column + 1).unwrap();
}

fn kitty(out: &mut Vec<u8>, png: &[u8], f: &Fit) {
    let data = base64(png);
    let bytes = data.as_bytes();
    let mut first = true;
    let mut at = 0;
    while at < bytes.len() {
        let end = (at + 4096).min(bytes.len());
        let more = if end < bytes.len() { 1 } else { 0 };
        out.extend_from_slice(b"\x1b_G");
        if first {
            // Shown where the cursor is, over so many cells; no answer wanted; the cursor not moved.
            write!(out, "a=T,f=100,q=2,C=1,c={},r={},", f.columns, f.rows).unwrap();
            first = false;
        }
        write!(out, "m={};", more).unwrap();
        out.extend_from_slice(&bytes[at..end]);
        out.extend_from_slice(b"\x1b\\");
        at = end;
    }
}

fn iterm2(out: &mut Vec<u8>, file: &[u8], f: &Fit) {
    write!(out, "\x1b]1337;File=inline=1;size={};width={};height={};preserveAspectRatio=1:", file.len(), f.columns, f.rows).unwrap();
    out.extend_from_slice(base64(file).as_bytes());
    out.push(7);
}

/// The 6 by 6 by 6 colour nearest `v` (0-255) in one channel, dithered by place.
fn level(v: u8, x: u32, y: u32) -> u32 {
    const BAYER: [[i32; 4]; 4] = [[0, 8, 2, 10], [12, 4, 14, 6], [3, 11, 1, 9], [15, 7, 13, 5]];
    let t = (BAYER[(y % 4) as usize][(x % 4) as usize] - 8) * 51 / 16;
    (((v as i32 + t).clamp(0, 255) as u32) * 5 + 127) / 255
}

fn sixel(out: &mut Vec<u8>, img: &DynamicImage, f: &Fit) {
    let rgb = img.resize_exact(f.width, f.height, FilterType::Triangle).to_rgb8();
    let (w, h) = (rgb.width(), rgb.height());
    let index: Vec<u8> = rgb
        .enumerate_pixels()
        .map(|(x, y, p)| (level(p[0], x, y) * 36 + level(p[1], x, y) * 6 + level(p[2], x, y)) as u8)
        .collect();
    write!(out, "\x1bPq\"1;1;{};{}", w, h).unwrap();
    let mut used = [false; 216];
    for &i in &index {
        used[i as usize] = true;
    }
    for (i, _) in used.iter().enumerate().filter(|(_, &u)| u) {
        let (r, g, b) = (i / 36, i / 6 % 6, i % 6);
        write!(out, "#{};2;{};{};{}", i, r * 20, g * 20, b * 20).unwrap();
    }
    let mut band = 0;
    while band * 6 < h {
        let mut present = [false; 216];
        for y in band * 6..(band * 6 + 6).min(h) {
            for x in 0..w {
                present[index[(y * w + x) as usize] as usize] = true;
            }
        }
        let mut first = true;
        for (colour, _) in present.iter().enumerate().filter(|(_, &p)| p) {
            if !first {
                out.push(b'$');
            }
            first = false;
            write!(out, "#{}", colour).unwrap();
            let mut run: Option<(u8, u32)> = None;
            let flush = |out: &mut Vec<u8>, run: Option<(u8, u32)>| {
                if let Some((ch, n)) = run {
                    if n > 3 {
                        write!(out, "!{}{}", n, ch as char).unwrap();
                    } else {
                        for _ in 0..n {
                            out.push(ch);
                        }
                    }
                }
            };
            for x in 0..w {
                let mut bits = 0u8;
                for k in 0..6 {
                    let y = band * 6 + k;
                    if y < h && index[(y * w + x) as usize] as usize == colour {
                        bits |= 1 << k;
                    }
                }
                let ch = 63 + bits;
                run = match run {
                    Some((c, n)) if c == ch => Some((c, n + 1)),
                    other => {
                        flush(out, other);
                        Some((ch, 1))
                    }
                };
            }
            flush(out, run);
        }
        out.push(b'-');
        band += 1;
    }
    out.extend_from_slice(b"\x1b\\");
}

fn halfblocks(out: &mut Vec<u8>, img: &DynamicImage, f: &Fit, row: u32, column: u32) {
    let rgb = img.resize_exact(f.columns, f.rows * 2, FilterType::Triangle).to_rgb8();
    for r in 0..f.rows {
        move_to(out, row + r, column);
        for c in 0..f.columns {
            let (top, bottom) = (rgb.get_pixel(c, r * 2), rgb.get_pixel(c, r * 2 + 1));
            write!(out, "\x1b[38;2;{};{};{}m\x1b[48;2;{};{};{}m\u{2580}", top[0], top[1], top[2], bottom[0], bottom[1], bottom[2]).unwrap();
        }
        out.extend_from_slice(b"\x1b[0m");
    }
}

fn show(args: &[String]) -> Result<Vec<u8>, String> {
    let n = |i: usize| args.get(i).and_then(|s| s.parse::<u32>().ok()).ok_or("show ROW COLUMN ROWS COLUMNS FILE".to_string());
    let (row, column, rows, columns) = (n(0)?, n(1)?, n(2)?, n(3)?);
    let path = args.get(4).ok_or("show ROW COLUMN ROWS COLUMNS FILE")?;
    let mut out = Vec::new();
    let p = protocol();
    if p == Protocol::None || rows == 0 || columns == 0 {
        return Ok(out);
    }
    let file = if path == "-" {
        // An image literal's, on the standard input: the base64 of the file, or an SVG's text itself.
        let mut text = String::new();
        std::io::Read::read_to_string(&mut std::io::stdin(), &mut text).map_err(|e| format!("standard input: {e}"))?;
        if text.trim_start().starts_with('<') {
            text.into_bytes()
        } else {
            unbase64(&text)
        }
    } else {
        std::fs::read(path).map_err(|e| format!("{path}: {e}"))?
    };
    let (cw, ch) = cell_size();
    if is_svg(&file) {
        // Drawn here, at the size it is shown at, and then shown as a picture of pixels is.
        let mut options = resvg::usvg::Options::default();
        options.fontdb_mut().load_system_fonts();
        let tree = resvg::usvg::Tree::from_data(&file, &options).map_err(|e| format!("{path}: {e}"))?;
        let size = tree.size();
        let f = fit(size.width().ceil().max(1.0) as u32, size.height().ceil().max(1.0) as u32, rows, columns, cw, ch);
        let mut pixmap = resvg::tiny_skia::Pixmap::new(f.width, f.height).ok_or(format!("{path}: no size"))?;
        let scale = resvg::tiny_skia::Transform::from_scale(f.width as f32 / size.width(), f.height as f32 / size.height());
        resvg::render(&tree, scale, &mut pixmap.as_mut());
        match p {
            Protocol::Kitty | Protocol::Iterm2 => {
                let png = pixmap.encode_png().map_err(|e| format!("{path}: {e}"))?;
                move_to(&mut out, row + f.down, column + f.right);
                if p == Protocol::Kitty {
                    kitty(&mut out, &png, &f);
                } else {
                    iterm2(&mut out, &png, &f);
                }
            }
            _ => {
                // Its colours as they are over black: where it is clear, black.
                let rgb = image::RgbImage::from_fn(f.width, f.height, |x, y| {
                    let c = pixmap.pixel(x, y).unwrap();
                    image::Rgb([c.red(), c.green(), c.blue()])
                });
                let img = DynamicImage::ImageRgb8(rgb);
                if p == Protocol::Sixel {
                    move_to(&mut out, row + f.down, column + f.right);
                    sixel(&mut out, &img, &f);
                } else {
                    halfblocks(&mut out, &img, &f, row + f.down, column + f.right);
                }
            }
        }
        return Ok(out);
    }
    let format = image::guess_format(&file).map_err(|e| format!("{path}: {e}"))?;
    match p {
        Protocol::Iterm2 => {
            // The terminal decodes it: only its size is read here.
            let (w, h) = image::ImageReader::with_format(std::io::Cursor::new(&file), format).into_dimensions().map_err(|e| format!("{path}: {e}"))?;
            let f = fit(w, h, rows, columns, cw, ch);
            move_to(&mut out, row + f.down, column + f.right);
            iterm2(&mut out, &file, &f);
        }
        _ => {
            let img = image::load_from_memory_with_format(&file, format).map_err(|e| format!("{path}: {e}"))?;
            let (w, h) = img.dimensions();
            match p {
                Protocol::Kitty => {
                    let f = fit(w, h, rows, columns, cw, ch);
                    move_to(&mut out, row + f.down, column + f.right);
                    if format == ImageFormat::Png {
                        kitty(&mut out, &file, &f);
                    } else {
                        let mut png = Vec::new();
                        img.write_to(&mut std::io::Cursor::new(&mut png), ImageFormat::Png).map_err(|e| format!("{path}: {e}"))?;
                        kitty(&mut out, &png, &f);
                    }
                }
                Protocol::Sixel => {
                    let f = fit(w, h, rows, columns, cw, ch);
                    move_to(&mut out, row + f.down, column + f.right);
                    sixel(&mut out, &img, &f);
                }
                _ => {
                    // A cell is two pixels, one over the other: each half as wide as high, where a cell is 1 by 2.
                    let f = fit(w, h, rows, columns, cw, ch);
                    halfblocks(&mut out, &img, &f, row + f.down, column + f.right);
                }
            }
        }
    }
    Ok(out)
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let result = match args.first().map(String::as_str) {
        Some("show") => show(&args[1..]),
        // Every image of kitty's deleted; the others' are cells, which clearing the text clears.
        Some("clear") => Ok(if protocol() == Protocol::Kitty { b"\x1b_Ga=d,d=A,q=2\x1b\\".to_vec() } else { Vec::new() }),
        Some("protocol") => Ok(format!("{:?}\n", protocol()).to_lowercase().into_bytes()),
        _ => Err("usage: heist-image show ROW COLUMN ROWS COLUMNS FILE | clear | protocol".to_string()),
    };
    match result {
        Ok(bytes) => {
            let mut stdout = std::io::stdout().lock();
            if stdout.write_all(&bytes).and_then(|_| stdout.flush()).is_err() {
                std::process::exit(1);
            }
        }
        Err(why) => {
            eprintln!("heist-image: {why}");
            std::process::exit(1);
        }
    }
}
