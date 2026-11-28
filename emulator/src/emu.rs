

use std::{panic, vec};


const MICROCODE: [u16; 256] = [0,14850,24832,27138,19203,19206,25089,14856,5897,19210,26625,14861,14862,6658,4865,14867,31234,14868,29441,5904,5906,14870,10007,14858,14873,9994,15131,26396,6173,14849,14879,26400,6145,10016,35073,35108,37889,43521,23042,62977,45825,1281,14895,19247,14893,26416,18224,27718,31814,14902,19254,14900,26423,18231,27719,31815,14909,19261,14907,26430,18238,27720,31816,14916,19268,14914,26437,18245,27722,31818,14923,52043,14921,26444,51020,27905,32001,14926,26447,18512,14929,26450,51201,51971,52053,25345,14935,10072,51978,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,2562];
const DECODER: [u8; 256] = [0,21,11,22,12,24,12,24,7,0,15,0,17,0,17,0,4,26,13,33,14,33,14,33,8,0,19,0,20,0,20,0,5,30,13,33,14,33,14,33,8,0,19,0,20,0,20,0,5,30,13,33,14,33,14,33,8,0,19,0,20,0,20,0,35,35,35,35,35,35,35,35,35,35,35,35,35,35,35,35,34,34,34,34,34,34,34,34,34,34,34,34,34,34,34,34,35,35,35,35,35,35,35,35,35,35,35,35,35,35,35,35,34,34,34,34,34,34,34,34,34,34,34,34,34,34,34,34,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,42,56,49,63,44,58,51,65,43,57,50,64,46,60,53,67,77,86,83,87,84,87,84,87,0,0,0,0,0,0,0,0,39,0,0,0,40,0,40,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,41,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0];

const Z: u8 = 0b1000;
const C: u8 = 0b0100;
const N: u8 = 0b0010;
const O: u8 = 0b0001;


fn zn_from_alu_result(result: u8) -> u8 {
    let mut flag: u8 = 0b0000; // ZCNO
    if result == 0 {
        flag |= Z;
    }
    if result & 0b10000000 > 0 {
        flag |= N;
    }
    flag
}

pub struct State {
    pub uir: u8,
    pub ir: u8,
    pub pc: u8,
    pub d0: u8,
    pub d1: u8,
    pub a: u8,
    pub b: u8,
    pub alu_mode: u8,
    pub roma: u8,
    pub rama: u8,
    pub ram: [u8;256],
    pub screen: [u8;8],
    pub input: u8,
    pub enter: u8, // 1 bit
}

impl State {
    pub fn new() -> Self {
        Self { uir: 2/*start on decode*/, ir: 0, pc: 0, d0: 0, d1: 0, a: 0, b: 0, alu_mode: 0, roma: 0, rama: 0, ram: [0u8;256], screen: [0u8;8], input: 0, enter: 0 }
    }
    pub fn alu_result(&self) -> (u8, u8) {
        match self.alu_mode & 0x0F {
            0 => {
                // dec
                let result = self.a.wrapping_sub(1);
                let mut flag = zn_from_alu_result(result);
                if self.a != 0 {
                    flag |= C;
                }
                if self.a == 128 {
                    flag |= O;
                }
                (result, flag)
            }
            1 => {
                // inc
                let result = self.a.wrapping_add(1);
                let mut flag = zn_from_alu_result(result);
                if self.a == 255 {
                    flag |= C;
                }
                if self.a == 127 {
                    flag |= O;
                }
                (result, flag)
            },
            2 => {
                // log2
                if self.a == 0 {
                    (0, Z|O)
                } else {
                    let result = 7u8 - u8::leading_zeros(self.a) as u8;
                    let flag = zn_from_alu_result(result);
                    (result, flag)
                }
            },
            3 => {
                // exp2
                let result = 1u8 << (self.a & 0b00000111);
                let mut flag = zn_from_alu_result(result);
                if self.a & 0b11111000 > 0 {
                    flag |= O;
                }
                (result, flag)
            },
            4 => {
                // bw not
                let result = !self.a;
                let flag = zn_from_alu_result(result);
                (result, flag)
            },
            5 => {
                // 2's comp
                let result = (!self.a).wrapping_add(1);
                let mut flag = zn_from_alu_result(result);
                if self.a == 0 {
                    flag |= C;
                }
                (result, flag)
            },
            6 => {
                // none
                (0, Z)
            }
            7 => {
                // compare
                (self.a, zn_from_alu_result(self.a))
            },
            8 => {
                // add
                let result_big = self.a as u16 + self.b as u16;
                let result = result_big as u8;
                let mut flags = zn_from_alu_result(result);
                if result_big & 256 != 0 {
                    flags |= C;
                }
                let a_neg = (self.a & 128) != 0;
                let b_neg = (self.b & 128) != 0;
                let result_neg = (result & 128) != 0;
                if a_neg == b_neg && a_neg != result_neg {
                    flags |= O;
                }
                (result, flags)
            },
            9 => {
                // sub
                let result_big = self.a as u16 + (!self.b) as u16 + 1;
                let result = result_big as u8;
                let mut flags = zn_from_alu_result(result);
                if result_big & 256 != 0 {
                    flags |= C;
                }
                let a_neg = (self.a & 128) != 0;
                let b_neg = (self.b & 128) != 0;
                let result_neg = (result & 128) != 0;
                if a_neg == b_neg && a_neg != result_neg {
                    flags |= O;
                }
                (result, flags)
            },
            10 => {
                // mult
                let result = self.a.wrapping_mul(self.b);
                let flags = zn_from_alu_result(result);
                (result, flags)
            }
            11 => {
                // bw xor
                let result = self.a ^ self.b;
                let flags = zn_from_alu_result(result);
                (result, flags)
            }
            12 => {
                // unsigned div
                if self.b == 0 {
                    (255, N|O)
                } else {
                    let result = self.a / self.b;
                    let flags = zn_from_alu_result(result);
                    (result, flags)
                }
            },
            13 => {
                // mod
                if self.b == 0 {
                    (0, Z|O)
                } else {
                    let result = self.a % self.b;
                    let flags = zn_from_alu_result(result);
                    (result, flags)
                }
            }
            14 => {
                // bw and
                let result = self.a & self.b;
                let flags = zn_from_alu_result(result);
                (result, flags)
            },
            15 => {
                // bw or
                let result = self.a | self.b;
                let flags = zn_from_alu_result(result);
                (result, flags)
            }
            _ => panic!()
        }
    }
}

enum Activate {
    PCNext,
    PC,
    D0,
    D1,
    Inst,
    ROM,
    RAM,
    RAMEnable,
    ALUSelect,
    ALU,
    Input,
    Mode(u8),
    Wait,
}

fn activate(uop: u16, op: u8) -> Vec<Activate> {
    let mut activate = match (uop & 0xF000) / 0x1000 {
        1 => match op & 0b00110000 {
            0b00000000 => vec![Activate::ROM],
            0b00010000 => vec![Activate::PC],
            0b00100000 => vec![Activate::D0],
            0b00110000 => vec![Activate::D1],
            _ => vec![]
        },
        2 => match op & 0b00000110 {
            0b00000000 => vec![Activate::ROM],
            0b00000010 => vec![Activate::PC],
            0b00000100 => vec![Activate::D0],
            0b00000110 => vec![Activate::D1],
            _ => vec![]
        },
        3 => vec![Activate::PCNext],
        4 => vec![Activate::D0],
        5 => vec![Activate::Inst, Activate::Mode(op & 0x0F), Activate::PCNext],
        6 => vec![Activate::ROM],
        7 => vec![Activate::RAM],
        8 => {
            if op & 0b00100000 > 0 {
                vec![Activate::ALUSelect, Activate::Mode(op & 0x0F)]
            } else {
                vec![Activate::Mode(op & 0x0F)]
            }
        },
        9 => vec![Activate::ALU],
        10 => vec![Activate::PCNext, Activate::Mode(op & 0x0F)],
        11 => vec![Activate::Input],
        12 => vec![Activate::D1],
        15 => vec![Activate::Wait],
        _ => vec![]
    };
    if uop & 0xF000 == 0x7000 || uop & 0x0F00 == 0x0800 {
        activate.insert(0, Activate::RAMEnable);
    }
    activate

}

enum Clock {
    IR,
    PC,
    D0,
    D1,
    Output,
    ResetEnter,
    RAMA,
    RAMWrite,
    ALU,
    ROMA 
}

fn clock(uop: u16, op: u8) -> Vec<Clock> {
    match (uop & 0x0F00) / 0x0100 {
        1 => vec![Clock::IR],
        2 => match op & 0b00110000 {
            0b00010000 => vec![Clock::PC],
            0b00100000 => vec![Clock::D0],
            0b00110000 => vec![Clock::D1],
            _ => vec![]
        },
        3 => match op & 0b00000110 {
            0b00000010 => vec![Clock::PC],
            0b00000100 => vec![Clock::D0],
            0b00000110 => vec![Clock::D1],
            _ => vec![]
        },
        4 => if op & 0b00100000 == 0 {
            vec![Clock::D0]
        } else {
            vec![Clock::D1]
        },
        5 => vec![Clock::Output],
        6 => vec![Clock::ResetEnter],
        7 => vec![Clock::RAMA],
        8 => vec![Clock::RAMWrite],
        9 => vec![Clock::ALU],
        10 => vec![Clock::ROMA, Clock::PC],
        11 => vec![Clock::ROMA],
        12 => vec![Clock::D0],
        13 => vec![Clock::D1],
        _ => vec![]
    }
}

fn branch_taken(mode: u8, flags: u8) -> bool {
    match mode & 0x0F {
        0 => flags & Z != 0,
        1 => flags & Z == 0,
        2 => flags & C != 0,
        3 => flags & C == 0,
        4 => flags & N != 0,
        5 => flags & N == 0,
        6 => flags & O != 0,
        7 => flags & O == 0,
        8 => (flags & N > 0) == (flags & O > 0),
        9 => (flags & N > 0) != (flags & O > 0),
        _ => false
    }
}

#[derive(Debug)]
pub struct MemMovement {
    pub pc_r: bool,
    pub pcnext_r:bool,
    pub d0_r: bool,
    pub d1_r: bool,
    pub rom_r: bool,
    pub alu_r: bool,
    pub ram_r: bool,
    pub in_r: bool,
    
    pub ir_w: bool,
    pub pc_w: bool,
    pub d0_w: bool,
    pub d1_w: bool,
    pub roma_w: bool,
    pub ab_w: bool,
    pub alumode_w: bool,
    pub rama_w: bool,
    pub ram_w: bool,
    pub out_w: bool,
    pub enter_w: bool,
    
    pub rom_addr: u8,
    pub ram_addr: u8,
}

impl MemMovement {
    pub fn new() -> Self {
        Self { pc_r: false, pcnext_r: false, d0_r: false, d1_r: false, rom_r: false, alu_r: false, ram_r: false, in_r: false, ir_w: false, pc_w: false, d0_w: false, d1_w: false, roma_w: false, ab_w: false, alumode_w: false, rama_w: false, rom_addr: 0, ram_addr: 0, ram_w: false, out_w: false, enter_w: false }
    }
}

pub fn step(state: &mut State, rom: &[u8;256]) -> MemMovement {

    let mut mvmt = MemMovement::new();
    mvmt.ram_addr = state.rama;
    mvmt.rom_addr = state.roma;

    let uop = MICROCODE[state.uir as usize];
    let mut bus: u8 = 0;
    let mut ram_enable = false;
    let mut inst = false;
    let mut alu_select = false;
    let mut mode = 0u8;
    let activate_lines = activate(uop, state.ir);
    for activate_line in &activate_lines {
        match activate_line {
            Activate::PCNext => {
                let (_, flags) = state.alu_result();
                if inst & branch_taken(mode, flags){
                    bus = state.d0;
                    mvmt.d0_r = true;
                } else {
                    bus = state.pc.wrapping_add(1);
                    mvmt.pcnext_r = true;
                }
            },
            Activate::PC => {
                bus = state.pc;
                mvmt.pc_r = true;
            },
            Activate::D0 => {
                bus = state.d0;
                mvmt.d0_r = true;
            },
            Activate::D1 => {
                bus = state.d1;
                mvmt.d1_r = true;
            },
            Activate::Inst => {
                inst = true;
            },
            Activate::ROM => {
                bus = rom[state.roma as usize];
                mvmt.rom_r = true;
            },
            Activate::RAM => {
                if ram_enable {
                    bus = state.ram[state.rama as usize];
                    mvmt.ram_r = true;
                } else {
                    bus = 0;
                }
            },
            Activate::RAMEnable => {
                ram_enable = true;
            },
            Activate::ALUSelect => {
                alu_select = true;
            },
            Activate::ALU => {
                (bus, _) = state.alu_result();
                mvmt.alu_r = true;
            },
            Activate::Input => {
                bus = state.input;
                mvmt.in_r = true;
            },
            Activate::Mode(m) => {
                mode = *m;
            },
            Activate::Wait => {
                if state.enter == 0 {
                    return mvmt;
                }
            },
        }
    }

    let clock_lines = clock(uop, state.ir);

    for clock_line in &clock_lines {
        match clock_line {
            Clock::IR => {
                state.ir = bus;
                mvmt.ir_w = true;
            },
            Clock::PC => {
                state.pc = bus;
                mvmt.pc_w = true;
            },
            Clock::D0 => {
                state.d0 = bus;
                mvmt.d0_w = true;
            },
            Clock::D1 => {
                state.d1 = bus;
                mvmt.d1_w = true;
            },
            Clock::Output => {
                for i in 0..8 {
                    state.screen[i] = state.ram[i+248];
                }
                mvmt.out_w = true;
            },
            Clock::ResetEnter => {
                state.enter = 0;
                mvmt.enter_w = true;
            },
            Clock::RAMA => {
                state.rama = bus;
                mvmt.rama_w = true;
            },
            Clock::RAMWrite => {
                if ram_enable {
                    state.ram[state.rama as usize] = bus;
                }
                mvmt.ram_w = true;
            },
            Clock::ALU => {
                (state.a, state.b) = if alu_select {
                    (state.d1, state.d0)
                } else {
                    (state.d0, state.d1)
                };
                state.alu_mode = mode;
                mvmt.ab_w = true;
                mvmt.alumode_w = true;
            },
            Clock::ROMA => {
                state.roma = bus;
                mvmt.roma_w = true;
            },
        }
    }

    let mut next_uir = uop as u8;
    if state.uir == 2 {
        // decode instruction.
        next_uir = DECODER[state.ir as usize];
    }
    else if state.uir == 37 {
        // check for branch
        let (_, flags) = state.alu_result();
        if branch_taken(mode, flags) {
            next_uir = 3; // ROMINST
        }
    }
    state.uir = next_uir;

    mvmt


}