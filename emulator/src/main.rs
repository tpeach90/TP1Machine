
mod emu;
mod tui;
mod util;

use std::{error::{self, Error}, fs, matches};

use argparse::{ArgumentParser, Store, StoreConst};
use crossterm::event::{self, KeyCode};


use crate::{emu::{MemMovement, State, step}, tui::{UIState, render}};

#[derive(Clone, Copy)]
enum InputFormat {
    Bin, Hex
}

fn parse_rom(contents: Vec<u8>, format: InputFormat) -> Result<[u8;256], Box<dyn Error>> {
    let clean = match format {
        InputFormat::Bin => {
            contents
        },
        InputFormat::Hex => {
            let contents_as_str = String::from_utf8(contents)?;
            let hex: Vec<u8> = contents_as_str
                .chars()
                .filter(|ch| "0123456789abcdefABCDEF".contains(*ch))
                .map(|ch| ch.to_lowercase())
                .flatten()
                .map(|ch| ch as u8)
                .collect();
            hex::decode(hex)?            
        },
    };
    if clean.len() > 256 {
        return Err("Input ROM cannot be more than 256 bytes".into())
    }
    let mut rom = [0u8;256];
    for (i, x) in clean.iter().enumerate() {
        rom[i] = *x;
    }
    Ok(rom)
}

fn main() -> Result<(), Box<dyn error::Error>> {

    let mut input_format = InputFormat::Hex;
    let mut input_path = String::new();

    {
        let mut ap = ArgumentParser::new();
        ap.set_description("emulator for the TP1 machine");
        let mut fmt = ap.refer(&mut input_format);
        fmt.add_option(&["-x", "--hex"], StoreConst(InputFormat::Hex), "Input ROM is in UTF-8 encoded hexadecimal format (default)");
        fmt.add_option(&["-b", "--bin"], StoreConst(InputFormat::Bin), "Input ROM is in binary format");
        ap.refer(&mut input_path)
            .add_argument("input file", Store, "Path of input ROM");
        ap.parse_args_or_exit();
    }

    let contents = fs::read(&input_path)?;

    let mut rom = parse_rom(contents, input_format)?;
    let mut emu_state = State::new();
    let mut ui_state = UIState::new();
    

    ratatui::run(|terminal| {
        let mut mvmt = MemMovement::new();
        loop {

            terminal.draw(|frame| {              
                render(frame, &emu_state, &mvmt, &rom, &mut ui_state);
            })?;

            if let Some(key) = event::read()?.as_key_press_event() {
                if ui_state.help_is_active {
                    match key.code {
                        KeyCode::Char('q') | KeyCode::Esc => {
                            ui_state.help_is_active = false;
                        }
                        _ => ()
                    }
                } else {
                    match key.code {
                        KeyCode::Char('q') | KeyCode::Esc => {
                            break Ok::<(), Box<dyn error::Error>>(());
                        }
                        KeyCode::Char('h') => {
                            ui_state.help_is_active = true;
                        }
                        KeyCode::Char(' ') => {
                            mvmt = step(&mut emu_state, &rom);
                            ui_state.disable();
                        }
                        KeyCode::Left | KeyCode::BackTab => {
                            ui_state.left();
                        }
                        KeyCode::Right | KeyCode::Tab => {
                            ui_state.right();
                        }
                        KeyCode::Up => {
                            ui_state.up();
                        }
                        KeyCode::Down => {
                            ui_state.down();
                        }
                        KeyCode::Char(ch) if matches!(ch, '0'..='9'|'a'..='f') => {
                            let digit = hex::decode(vec!['0' as u8, ch as u8])?[0];
                            ui_state.modify_val(&mut emu_state, &mut rom, digit);
                        }
                        KeyCode::Backspace | KeyCode::Delete => {
                            ui_state.backspace_val(&mut emu_state, &mut rom);
                        }
                        _ => ()
                    }
                }
            }

        }
    })?;
    Ok(())
}
