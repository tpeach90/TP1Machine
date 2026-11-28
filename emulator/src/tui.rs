use std::vec;
use ratatui::{Frame, layout::{Constraint, Layout, Rect}, style::{Color, Style}, text::{Line, Span}, widgets::{Block, Padding, Paragraph, Row, Table, TableState}};
use crate::{emu::{MemMovement, State}, util::clamp};


pub fn render(frame: &mut Frame, state: &State, mvmt: &MemMovement, rom: &[u8;256], ui_state: &mut UIState) {
    if ui_state.help_is_active {
        render_help(frame);
    } else {
        render_main(frame, state, mvmt, rom, ui_state);
    }
}

const HELP_TEXT: &str = "
space       advance emulator
arrow keys  select value to modify
0-9, a-f    enter new value in hex
backspace   erase last hex digit
q/esc       close this menu or quit
";

pub fn render_help(frame: &mut Frame) {
    let paragraph = Paragraph::new(HELP_TEXT);
    frame.render_widget(paragraph, frame.area());
}

pub fn render_main(frame: &mut Frame, state: &State, mvmt: &MemMovement, rom: &[u8;256], ui_state: &mut UIState) {
    let vertical_layout = Layout::vertical([Constraint::Length(1), Constraint::Length(19), Constraint::Length(4)]).spacing(0);
    let [top, middle, bottom] = frame.area().layout(&vertical_layout);
    
    let rom_ram_layout = Layout::horizontal([Constraint::Length(53); 2]).spacing(1);
    let [rom_blk, ram_blk] = middle.layout(&rom_ram_layout);
    
    let [register_blk, io_blk] = bottom.layout(&rom_ram_layout);

    let title = Line::from_iter([
        Span::from("TP1 Emulator"),
        Span::from(" (Press 'h' for help, 'q' to quit)"),
    ]);
    frame.render_widget(title.centered(), top);

    let rom_read_loc = if mvmt.rom_r {Some(mvmt.rom_addr)} else {None};
    let ram_read_loc = if mvmt.ram_r {Some(mvmt.ram_addr)} else {None};
    let ram_write_loc = if mvmt.ram_w {Some(mvmt.ram_addr)} else {None};
    render_memory_block(frame, rom_blk, "ROM", rom, rom_read_loc, None, &mut ui_state.rom);
    render_memory_block(frame, ram_blk, "RAM", &state.ram, ram_read_loc, ram_write_loc, &mut ui_state.ram);

    render_registers(frame, register_blk, "Registers", state, mvmt, &mut ui_state.register);
    render_io(frame, io_blk, "IO", state, mvmt, &mut ui_state.io);
}


pub fn render_memory_block(frame: &mut Frame, area: Rect, title: &str, mem: &[u8;256], read_loc:Option<u8>, write_loc:Option<u8>, table_state: &mut TableState) {
    let chunk_size = 16;
    let Styles{normal_style, read_style, write_style, highlight_style, header_style, ..} = Styles::get();

    let mut rows: Vec<Row> = vec![];
    for (i, chunk) in mem.chunks(chunk_size).enumerate() {
        let mut spans: Vec<Span> = Vec::new();
        spans.push(Span::styled(format!("{:01x}", i), header_style));
        for (j, val) in chunk.iter().enumerate() {
            let hex = format!("{:02x}", val);
            let style;
            if read_loc.is_some_and(|loc| loc == (i*chunk_size+j) as u8) {
                style = read_style;
            } else if write_loc.is_some_and(|loc| loc == (i*chunk_size+j) as u8) {
                style = write_style;
            } else {
                style = normal_style;
            }
            spans.push(Span::styled(hex, style));
        }
        rows.push(Row::new(spans));
    }
    let mut widths = vec![Constraint::Length(2);mem.len()/chunk_size];
    widths.insert(0, Constraint::Length(1));
    let header = Row::new(" 0123456789abcdef".chars().map(|ch| Span::styled(ch.to_string(), header_style)));
    let table = Table::new(rows, widths)
        .header(header)
        .column_spacing(1)
        .cell_highlight_style(highlight_style);
    let block = Block::bordered()
        .title(title)
        .padding(Padding::new(1, 1, 0, 0));
    frame.render_stateful_widget(table.block(block), area, table_state);
}

struct Styles {
    normal_style: Style,
    read_style: Style,
    read_inc_style: Style,
    write_style: Style,
    highlight_style: Style,
    header_style: Style
}
impl Styles {
    fn get() -> Self {
        Self {
            normal_style: Style::default(),
            read_style: Style::default().fg(Color::Black).bg(Color::Yellow),
            read_inc_style: Style::default().fg(Color::White).bg(Color::Red),
            write_style: Style::default().fg(Color::Black).bg(Color::LightBlue),
            highlight_style: Style::default().fg(Color::Black).bg(Color::White),
            header_style: Style::new().bold(),
        }
    }
}

pub fn render_registers(frame: &mut Frame, area: Rect, title: &str, state: &State, mvmt: &MemMovement, register_state: &mut TableState) {

    let block = Block::bordered()
        .title(title)
        .padding(Padding::new(1, 1, 0, 0));

    let Styles{normal_style, read_style, read_inc_style, write_style, highlight_style, header_style, ..} = Styles::get();

    let registers = [
        ("UIR", format!("{:02x}", state.uir), normal_style),
        ("IR", format!("{:02x}", state.ir), if mvmt.ir_w {write_style} else {normal_style}),
        ("PC", format!("{:02x}", state.pc), if mvmt.pcnext_r {read_inc_style} else if mvmt.pc_w {write_style} else if mvmt.pc_r {read_style} else {normal_style}),
        ("D0", format!("{:02x}", state.d0), if mvmt.d0_w {write_style} else if mvmt.d0_r {read_style} else {normal_style}),
        ("D1", format!("{:02x}", state.d1), if mvmt.d1_w {write_style} else if mvmt.d1_r {read_style} else {normal_style}),
        ("A ", format!("{:02x}", state.a), if mvmt.ab_w {write_style} else {normal_style}),
        ("B ", format!("{:02x}", state.b), if mvmt.ab_w {write_style} else {normal_style}),
        ("MODE", format!("{:01x}", state.alu_mode), if mvmt.alumode_w {write_style} else {normal_style}),
        ("RESULT", format!("{:02x}", state.alu_result().0), if mvmt.alu_r {read_style} else {normal_style}),
        ("ROMA", format!("{:02x}", state.roma), if mvmt.roma_w {write_style} else {normal_style}),
        ("RAMA", format!("{:02x}", state.rama), if mvmt.rama_w {write_style} else {normal_style}),
    ];
    let header = Row::new(registers.iter().map(|(name, _, _)| *name))
    .style(header_style);
    let row = Row::new(registers.iter().map(|(_, content, style)|
        Span::styled(content, *style)
    ));
    let widths = registers.iter().map(|(name,..)|
        Constraint::Length((name.len()) as u16)
    );
    let table = Table::new([row], widths)
        .header(header)
        .column_spacing(1)
        .cell_highlight_style(highlight_style);
    frame.render_stateful_widget(table.block(block), area, register_state);
}

pub fn render_io(frame: &mut Frame, area: Rect, title: &str, state: &State, mvmt: &MemMovement, io_state: &mut TableState)  {
    let block = Block::bordered()
        .title(title)
        .padding(Padding::new(1, 1, 0, 0));

    let Styles{normal_style, read_style, write_style, header_style, highlight_style, ..} = Styles::get();

    let registers = [
        ("S0", format!("{:02x}", state.screen[0]), if mvmt.out_w {write_style} else {normal_style}),
        ("S1", format!("{:02x}", state.screen[1]), if mvmt.out_w {write_style} else {normal_style}),
        ("S2", format!("{:02x}", state.screen[2]), if mvmt.out_w {write_style} else {normal_style}),
        ("S3", format!("{:02x}", state.screen[3]), if mvmt.out_w {write_style} else {normal_style}),
        ("S4", format!("{:02x}", state.screen[4]), if mvmt.out_w {write_style} else {normal_style}),
        ("S5", format!("{:02x}", state.screen[5]), if mvmt.out_w {write_style} else {normal_style}),
        ("S6", format!("{:02x}", state.screen[6]), if mvmt.out_w {write_style} else {normal_style}),
        ("S7", format!("{:02x}", state.screen[7]), if mvmt.out_w {write_style} else {normal_style}),
        ("IN", format!("{:02x}", state.input), if mvmt.in_r {read_style} else {normal_style}),
        ("ENTER", format!("{:01x}", state.enter), if mvmt.enter_w {read_style} else {normal_style}),
    ];
    let header = Row::new(registers.iter().map(|(name, _, _)| *name))
    .style(header_style);
    let row = Row::new(registers.iter().map(|(_, content, style)|
        Span::styled(content, *style)
    ));
    let widths = registers.iter().map(|(name,..)|
        Constraint::Length((name.len()) as u16)
    );
    let table = Table::new([row], widths)
        .cell_highlight_style(highlight_style)
        .header(header)
        .column_spacing(1);
    frame.render_stateful_widget(table.block(block), area, io_state);
}

pub struct UIState {
    pub register: TableState,
    pub io: TableState,
    pub rom: TableState,
    pub ram: TableState,
    pub x: usize,
    pub y: usize,
    pub table_x: usize,
    pub table_y: usize,
    pub help_is_active: bool,
}
impl UIState {
    pub fn new() -> Self {
        let mut s = Self {
            register: TableState::default(),
            io: TableState::default(),
            rom: TableState::default(),
            ram: TableState::default(),
            x:0,
            y:0,
            table_x: 0,
            table_y: 0,
            help_is_active: false
        };
        s.normalize_table_coords();
        s
    }
    fn all_table_states(&mut self) -> Vec<&mut TableState>{
        vec![&mut self.register, &mut self.io, &mut self.rom, &mut self.ram]
    }

    fn coords_to_table_state(&mut self, x: usize, y: usize) -> Option<&mut TableState> {
        match (x, y) {
            (0,0) => Some(&mut self.rom),
            (1,0) => Some(&mut self.ram),
            (0,1) => Some(&mut self.register),
            (1,1) => Some(&mut self.io),
            _ => None
        }
    }
    fn table_bounds(x: usize, y: usize) -> Option<(usize, usize, usize, usize)> {
        // (min_x, max_x, min_y, max_y)
        match (x, y) {
            (0,0) | (1,0) => Some((1, 16, 0, 15)),
            (0,1) => Some((0, 10, 0, 0)),
            (1,1) => Some((0, 9, 0, 0)),
            _ => None,
        }
    }

    fn normalize_table_coords(&mut self) -> (usize, usize, usize, usize) {
        match UIState::table_bounds(self.x, self.y) {
            Some((min_x, max_x, min_y, max_y)) => {
                self.table_x = clamp(self.table_x, min_x, max_x);
                self.table_y = clamp(self.table_y, min_y, max_y);
                (self.x, self.y, self.table_x, self.table_y)
            },
            None => {
                self.x = 0;
                self.y = 0;
                self.normalize_table_coords()
            }
        }
    }
    pub fn refresh(&mut self) {
        self.all_table_states().iter_mut().for_each(|state|
            state.select(None)
        );
        let (_, _, table_x, table_y) = self.normalize_table_coords();
        let ts = self.coords_to_table_state(self.x, self.y).unwrap();
        ts.select_column(Some(table_x));
        ts.select(Some(table_y));
    }

    pub fn disable(&mut self) {
        self.all_table_states().iter_mut().for_each(|state|
            state.select(None)
        );
    }

    pub fn left(&mut self) {
        if self.table_x == 0 || self.table_x - 1 < UIState::table_bounds(self.x, self.y).unwrap().0 {
            if UIState::table_bounds(self.x.wrapping_sub(1), self.y).is_some() {
                self.x = self.x.wrapping_sub(1);
                self.table_x = usize::MAX;
            }
        } else {
            self.table_x -= 1;
        }
        self.normalize_table_coords();
        self.refresh();
    }

    pub fn right(&mut self) {
        if self.table_x + 1 > UIState::table_bounds(self.x, self.y).unwrap().1 {
            if UIState::table_bounds(self.x + 1, self.y).is_some() {
                self.x += 1;
                self.table_x = 0;
            }
        } else {
            self.table_x += 1;
        }
        self.normalize_table_coords();
        self.refresh();
    }

    pub fn up(&mut self) {
        if self.table_y == 0 || self.table_y - 1 < UIState::table_bounds(self.x, self.y).unwrap().2 {
            if UIState::table_bounds(self.x, self.y.wrapping_sub(1)).is_some() {
                self.y = self.y.wrapping_sub(1);
                self.table_y = usize::MAX;
            }
        } else {
            self.table_y -= 1;
        }
        self.normalize_table_coords();
        self.refresh();
    }

    pub fn down(&mut self) {
        if self.table_y + 1 > UIState::table_bounds(self.x, self.y).unwrap().3 {
            if UIState::table_bounds(self.x, self.y + 1).is_some() {
                self.y += 1;
                self.table_y = 0;
            }
        } else {
            self.table_y += 1;
        }
        self.normalize_table_coords();
        self.refresh();
    }

    // size in bits
    pub fn get_current_loc_and_size<'a>(&self, state: &'a mut State, rom: &'a mut [u8;256]) -> Option<(&'a mut u8, usize)>{
        match self {
            Self { x: 0, y: 0, table_x, table_y, .. } => {
                Some((rom.get_mut(16*table_y + table_x - 1).unwrap(), 8))
            },
            Self { x: 1, y: 0, table_x, table_y, .. } => {
                Some((state.ram.get_mut(16*table_y + table_x - 1).unwrap(), 8))
            },
            Self { x: 0, y: 1, table_x, .. } => match table_x {
                0 => Some((&mut state.uir, 8)),
                1 => Some((&mut state.ir, 8)),
                2 => Some((&mut state.pc, 8)),
                3 => Some((&mut state.d0, 8)),
                4 => Some((&mut state.d1, 8)),
                5 => Some((&mut state.a, 8)),
                6 => Some((&mut state.b, 8)),
                7 => Some((&mut state.alu_mode, 4)),
                8 => None, // alu result. not editable
                9 => Some((&mut state.roma, 8)),
                10 => Some((&mut state.rama, 8)),
                _ => None
            },
            Self { x: 1, y: 1, table_x, .. } => match table_x {
                0..=7 => Some((state.screen.get_mut(*table_x).unwrap(), 8)),
                8 => Some((&mut state.input, 8)),
                9 => Some((&mut state.enter, 1)),
                _ => None
            }
            _ => None
        }
    }

    pub fn modify_val(&mut self, state: &mut State, rom: &mut [u8;256], digit: u8) {
        let loc_and_size = self.get_current_loc_and_size(state, rom);
        match loc_and_size {
            Some((loc, size)) => {
                if size == 1 {
                    if digit == 0 || digit == 1 {
                        *loc = digit;
                    } 
                } else if size == 4 {
                    *loc = digit;
                } else if size == 8 {
                    *loc = ((*loc & 0x0F)*0x10).wrapping_add(digit);
                }
            },
            None => ()
        }
        self.refresh();
    }

    pub fn backspace_val(&self, state: &mut State, rom: &mut [u8;256]) {
        let loc_and_size = self.get_current_loc_and_size(state, rom);
        match loc_and_size {
            Some((loc, ..)) => {
                *loc /= 0x10;
            },
            None => ()
        }
    } 

}
