//! One instance per worker. JS fills the input before calling dem_decode,
//! then copies out the returned samples before the next decode.
use super::*;
use std::cell::RefCell;

struct Arena {
    input: [u8; 1 << 19],
    scratch: [i32; SIZE],
    output: [u16; SIZE],
    parent: [u16; SIZE],
    anchors: [anchors::Anchor; anchors::PATCHES],
}

thread_local! {
    static ARENA: RefCell<Arena> = const { RefCell::new(Arena {
        input: [0; 1 << 19],
        scratch: [0; SIZE],
        output: [0; SIZE],
        parent: [0; SIZE],
        anchors: [[0.; 7]; anchors::PATCHES],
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

#[unsafe(no_mangle)]
pub extern "C" fn dem_labels(base: f32, step: f32) -> usize {
    ARENA.with_borrow_mut(|a| anchors::extract(&a.output, base, step, &mut a.anchors))
}

#[unsafe(no_mangle)]
pub extern "C" fn dem_anchors() -> *const anchors::Anchor {
    ARENA.with_borrow(|a| a.anchors.as_ptr())
}

// Both inputs are ordinary D1 payloads. Save the coarse grid across one
// more decode, without copying either uncompressed grid through JS.
#[unsafe(no_mangle)]
pub extern "C" fn dem_save_parent() {
    ARENA.with_borrow_mut(|a| a.parent.copy_from_slice(&a.output));
}

#[unsafe(no_mangle)]
pub extern "C" fn dem_blended_labels(
    base: f32,
    step: f32,
    parent_base: f32,
    parent_step: f32,
    scale: f32,
    x: f32,
    y: f32,
    mask: u16,
    width: f32,
) -> usize {
    ARENA.with_borrow_mut(|a| {
        let blend = anchors::Blend {
            parent: &a.parent,
            base: parent_base,
            step: parent_step,
            scale,
            offset: [x, y],
            mask,
            width,
        };
        anchors::extract_surface(&a.output, base, step, Some(blend), &mut a.anchors)
    })
}
