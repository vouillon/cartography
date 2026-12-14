//! One instance per worker. JS fills the input before calling dem_decode,
//! then copies out the returned samples before the next decode.
use super::*;
use std::cell::RefCell;

struct Arena {
    input: [u8; 1 << 19],
    scratch: [i32; SIZE],
    output: [u16; SIZE],
}

thread_local! {
    static ARENA: RefCell<Arena> = const { RefCell::new(Arena {
        input: [0; 1 << 19],
        scratch: [0; SIZE],
        output: [0; SIZE],
    }) };
}

#[unsafe(no_mangle)]
pub extern "C" fn dem_input() -> *mut u8 {
    ARENA.with_borrow_mut(|a| a.input.as_mut_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn dem_decode(len: usize) -> *const u16 {
    ARENA.with_borrow_mut(|a| {
        if len < a.input.len() && decode(&a.input[..len], &mut a.scratch, &mut a.output).is_some() {
            a.output.as_ptr()
        } else {
            std::ptr::null()
        }
    })
}
