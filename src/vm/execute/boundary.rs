use super::{ReturnControl, VM};
use crate::nan_value::{AllocSpace, LaneMark, NanValue};
use crate::vm::opcode::{RETURN, TAIL_CALL_KNOWN, TAIL_CALL_SELF};
use crate::vm::profile::ReturnPathProfileKind;
use crate::vm::types::CallFrame;

impl VM {
    fn result_uses_frame_local_heap(&self, frame: &CallFrame, result: NanValue) -> bool {
        result.heap_index().is_some_and(|index| {
            self.arena.is_frame_local_index(
                index,
                frame.arena_mark,
                frame.yard_mark,
                frame.handoff_mark,
            )
        })
    }

    /// Drop the frame's young region without rewriting anything.
    ///
    /// The result handle test alone is not enough. It says the handle we hand
    /// back does not point into the region about to go, but says nothing about
    /// what that value CONTAINS — and an owned in-place vector write can leave
    /// a vector below the marks holding a value allocated above them. The
    /// frame's `inplace_write_escaped` flag is what reports that; while it is
    /// set the frame must go the long way round, where the references are
    /// rewritten before anything is dropped.
    fn can_fast_return_with_young_truncate(&self, frame: &CallFrame, result: NanValue) -> bool {
        !frame.globals_dirty
            && !frame.yard_dirty
            && !frame.handoff_dirty
            && !frame.inplace_write_escaped
            && self.arena.yard_len() == frame.yard_mark as usize
            && self.arena.handoff_len() == frame.handoff_mark as usize
            && self.arena.young_len() > frame.arena_mark as usize
            && !self.result_uses_frame_local_heap(frame, result)
    }

    /// Compact the stable space, keeping what the live program still names.
    ///
    /// The symbol table joins the frame roots, the globals and the chunk
    /// constants here. It holds values of its own — `BranchPath.Root` is an
    /// arena record — and this collection rebuilds the stable space from its
    /// roots alone, so a value it does not see is dropped and every index
    /// after it moves.
    pub(super) fn collect_stable_roots(&mut self, frame_roots: &mut [NanValue]) {
        // Only arena references are rewritten, and an immediate root has no
        // effect on the collection, so the globals, constants and symbols
        // that cannot hold one are left out of the root list. The ones that
        // are passed keep the order the full walk gave them, which is the
        // order the compacted stable space is rebuilt in. Walking everything
        // made each top-level return proportional to the size of the program
        // — and `aver verify` compiles a helper chunk, a global and a symbol
        // per case, so every case paid for every other case.
        let root_count = frame_roots.len();
        let global_count = self.heap_global_slots.len();
        let constant_count = self.heap_constant_slots.len();
        let mut all_roots = Vec::with_capacity(root_count + global_count + constant_count);
        all_roots.extend_from_slice(frame_roots);
        for &slot in &self.heap_global_slots {
            all_roots.push(self.globals[slot as usize]);
        }
        for &(chunk, slot) in &self.heap_constant_slots {
            all_roots.push(self.code.functions[chunk as usize].constants[slot as usize]);
        }
        let symbols_offset = all_roots.len();
        for &symbol_id in &self.heap_symbol_ids {
            all_roots.extend(
                self.code
                    .symbols
                    .symbol_values_mut(symbol_id)
                    .map(|value| *value),
            );
        }
        let host_offset = all_roots.len();
        all_roots.extend_from_slice(&self.host_roots);
        self.arena.collect_stable_from_roots(&mut all_roots);
        self.host_roots.copy_from_slice(&all_roots[host_offset..]);

        frame_roots.copy_from_slice(&all_roots[..root_count]);
        let constants_offset = root_count + global_count;
        for (&slot, value) in self
            .heap_global_slots
            .iter()
            .zip(&all_roots[root_count..constants_offset])
        {
            self.globals[slot as usize] = *value;
        }
        for (&(chunk, slot), value) in self
            .heap_constant_slots
            .iter()
            .zip(&all_roots[constants_offset..symbols_offset])
        {
            self.code.functions[chunk as usize].constants[slot as usize] = *value;
        }
        let mut symbol_values = all_roots[symbols_offset..host_offset].iter().copied();
        for &symbol_id in &self.heap_symbol_ids {
            for (slot, value) in self
                .code
                .symbols
                .symbol_values_mut(symbol_id)
                .zip(&mut symbol_values)
            {
                *slot = value;
            }
        }
    }

    /// Finish the frame's regions before the tail call reuses it.
    ///
    /// Returns whether this operation discharged the suffix paired with
    /// `lane_mark`. An unrelated epoch bump, such as promotion of dirty globals,
    /// is not enough: the caller may only rebase the mark when the frame's own
    /// young/yard/handoff suffix was evacuated or promoted.
    ///
    /// Each boundary moves the step's survivors above `yard_mark` and the
    /// caller then advances the mark past them, so what a later step drops
    /// stays below the mark until the frame returns. Every so often the
    /// boundary therefore compacts from `yard_base` instead, keeping only what
    /// the carried arguments still reach. It waits until the yard has grown by
    /// a multiple of what the last such compaction cost, so the loop pays a
    /// bounded amount per entry it allocates. The multiple is at least two and
    /// grows with how little that compaction dropped: a loop whose values all
    /// stay live gains little from compacting, and compacting it whenever it
    /// doubled made it twice as slow, while one that drops what it carries
    /// still holds no more than about three times what is live.
    pub(super) fn finalize_frame_locals_for_tail_call(
        &mut self,
        frame_roots: &mut [NanValue],
    ) -> bool {
        let frame = self.frames.last().expect("tail call runs in a frame");
        let CallFrame {
            arena_mark,
            yard_base,
            yard_mark,
            handoff_mark,
            lane_base,
            lane_mark,
            globals_dirty,
            inplace_write_escaped,
            yard_budget,
            ..
        } = *frame;
        if globals_dirty {
            self.arena.promote_roots_to_stable(&mut self.globals, false);
        }

        let has_local_young = self.arena.young_len() > arena_mark as usize;
        let has_local_yard = self.arena.yard_len() > yard_mark as usize;
        let has_local_handoff = self.arena.handoff_len() > handoff_mark as usize;

        const FULL_COMPACTION_SLACK: usize = 64;
        if yard_mark > yard_base
            && self.arena.yard_len() - yard_base as usize
                > yard_budget as usize + FULL_COMPACTION_SLACK
        {
            let reads = |arena: &crate::nan_value::Arena| {
                arena.map_entries_scanned()
                    + arena.list_elements_scanned()
                    + arena.vector_elements_scanned()
            };
            let reads_before = reads(&self.arena);
            let held = self.arena.young_len() - arena_mark as usize + self.arena.yard_len()
                - yard_base as usize
                + self.arena.handoff_len()
                - handoff_mark as usize;
            self.arena.evacuate_frame_to_yard(
                arena_mark,
                yard_base,
                handoff_mark,
                lane_base,
                frame_roots,
                inplace_write_escaped,
            );
            let live = self.arena.yard_len() - yard_base as usize;
            let work = live as u64 + reads(&self.arena) - reads_before;
            let dropped = held.saturating_sub(live).max(1);
            let multiple = (4 * live / dropped).clamp(2, 64) as u64;
            let frame = self.frames.last_mut().expect("tail call runs in a frame");
            frame.yard_budget = u32::try_from(live as u64 + multiple * work).unwrap_or(u32::MAX);
            return true;
        }

        // A call in this step handed its result up as a block at the start of
        // the frame's handoff region — see the same case in
        // `finalize_frame_return_to_caller`. Moving it into the yard would copy
        // the carried state at every step, and again from the yard at the
        // final return, so it stays in handoff: what the step added above it
        // is evacuated there too and extends it, and the yard does not grow.
        // Once the block holds too much that may be dead, the whole region is
        // evacuated afresh, still into handoff.
        //
        // The frame keeps its lane mark. A rebase claims that everything this
        // frame owned before it now lies below the marks, and the block is
        // still in the frame's handoff region.
        if !inplace_write_escaped
            && let Some(block) = self
                .arena
                .handoff_block_at(handoff_mark, arena_mark, yard_mark)
        {
            let from = if block.holds_little_dead() {
                block.end
            } else {
                handoff_mark
            };
            if has_local_young || has_local_yard || self.arena.handoff_len() > from as usize {
                self.arena.evacuate_frame_to_handoff(
                    arena_mark,
                    yard_mark,
                    from,
                    lane_mark,
                    frame_roots,
                    false,
                );
                self.arena.note_handoff_handed_up(handoff_mark);
            }
            return false;
        }

        if has_local_yard || has_local_handoff {
            self.arena.evacuate_frame_to_yard(
                arena_mark,
                yard_mark,
                handoff_mark,
                lane_mark,
                frame_roots,
                inplace_write_escaped,
            );
            return true;
        }

        if has_local_young {
            // Small young growth (≤4 entries) means the iteration appended a
            // few objects (e.g. one cons cell) without significant temporaries.
            // Skip promotion — the entries stay in young, protected by
            // arena_mark.  The next return boundary will evacuate them.
            let young_growth = self.arena.young_len() - arena_mark as usize;
            if young_growth > 4 {
                self.arena.promote_young_roots_to_yard(
                    arena_mark,
                    lane_mark,
                    frame_roots,
                    inplace_write_escaped,
                );
                return true;
            }
        }
        false
    }

    /// Finish the frame's regions on a return to the frame below it, and
    /// record what the return leaves in handoff as the block the caller may
    /// keep — see `HandoffBlock`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn finalize_frame_return_to_caller(
        &mut self,
        arena_mark: u32,
        yard_base: u32,
        handoff_mark: u32,
        lane_mark: LaneMark,
        globals_dirty: bool,
        inplace_write_escaped: bool,
        frame_roots: &mut [NanValue],
    ) -> (bool, bool) {
        let dirty = self.finalize_frame_regions_for_return(
            arena_mark,
            yard_base,
            handoff_mark,
            lane_mark,
            globals_dirty,
            inplace_write_escaped,
            frame_roots,
        );
        self.arena.note_handoff_handed_up(handoff_mark);
        dirty
    }

    #[allow(clippy::too_many_arguments)]
    fn finalize_frame_regions_for_return(
        &mut self,
        arena_mark: u32,
        yard_base: u32,
        handoff_mark: u32,
        lane_mark: LaneMark,
        globals_dirty: bool,
        inplace_write_escaped: bool,
        frame_roots: &mut [NanValue],
    ) -> (bool, bool) {
        if globals_dirty {
            self.arena.promote_roots_to_stable(&mut self.globals, false);
        }
        let has_local_young = self.arena.young_len() > arena_mark as usize;
        let has_local_yard = self.arena.yard_len() > yard_base as usize;
        let has_local_handoff = self.arena.handoff_len() > handoff_mark as usize;
        let handoff_growth = self
            .arena
            .handoff_len()
            .saturating_sub(handoff_mark as usize);
        let result_is_single_local_handoff = matches!(
            frame_roots,
            [result]
                if result
                    .heap_index()
                    .is_some_and(|index| self.arena.is_handoff_index_in_region(index, handoff_mark))
                    && handoff_growth == 1
        );

        // Ordinary helper returns often build their final value directly in
        // handoff. We can keep that suffix in place cheaply when the frame is
        // "pure handoff" or "pure young". Mixed young+handoff returns still
        // go through full evacuation so nested refs stay correct.
        if !has_local_yard && !has_local_young {
            self.arena.truncate_to(arena_mark);
            self.arena.truncate_yard_to(yard_base);
            return (false, has_local_handoff);
        }

        if !has_local_yard && !has_local_handoff {
            self.arena.promote_young_roots_to_handoff(
                arena_mark,
                lane_mark,
                frame_roots,
                inplace_write_escaped,
            );
            self.arena.truncate_yard_to(yard_base);
            return (false, self.arena.handoff_len() > handoff_mark as usize);
        }

        if !has_local_yard && has_local_young && result_is_single_local_handoff {
            self.arena.promote_young_roots_to_handoff(
                arena_mark,
                lane_mark,
                frame_roots,
                inplace_write_escaped,
            );
            self.arena.truncate_yard_to(yard_base);
            return (false, self.arena.handoff_len() > handoff_mark as usize);
        }

        // The value a call below handed up, recorded as a block at the start
        // of this frame's handoff region by that call's own boundary and
        // pointing at nothing this frame's young or yard regions hold: the
        // usual shape
        // of a state threaded through every call and returned again. A full
        // evacuation would copy all of it again, at every level it passes
        // through. Only what lies above the block moves; the block stays
        // where it is and becomes the start of the block the caller sees.
        if !inplace_write_escaped
            && let Some(block) = self
                .arena
                .handoff_block_at(handoff_mark, arena_mark, yard_base)
            && block.holds_little_dead()
        {
            let (yard_dirty, _) = self.arena.evacuate_frame_to_handoff(
                arena_mark,
                yard_base,
                block.end,
                lane_mark,
                frame_roots,
                false,
            );
            return (yard_dirty, true);
        }

        if has_local_young || has_local_yard || has_local_handoff {
            return self.arena.evacuate_frame_to_handoff(
                arena_mark,
                yard_base,
                handoff_mark,
                lane_mark,
                frame_roots,
                inplace_write_escaped,
            );
        }

        self.arena.truncate_to(arena_mark);
        self.arena.truncate_yard_to(yard_base);
        self.arena.truncate_handoff_to(handoff_mark);
        (false, false)
    }

    /// Finish the frame whose caller is not another frame — the callee of a
    /// `call_function`, and the top-level entry point.
    ///
    /// Promotion answers most of what the truncations below could break:
    /// a root in young, yard or handoff is taken to stable wholesale, contents
    /// and all, with no region test to skip past. A root already IN stable is
    /// the exception — it moves nowhere, and `inplace_write_escaped` is the
    /// only thing that says it may nevertheless be holding a value the
    /// truncations are about to drop. A vector promoted to stable by an earlier
    /// return of this same kind, handed to a callee and written into by
    /// `VECTOR_SET_OR_KEEP`'s owned branch, is exactly that shape.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn finalize_frame_return(
        &mut self,
        arena_mark: u32,
        yard_base: u32,
        handoff_mark: u32,
        _lane_mark: LaneMark,
        globals_dirty: bool,
        inplace_write_escaped: bool,
        frame_roots: &mut [NanValue],
    ) {
        if globals_dirty {
            self.arena.promote_roots_to_stable(&mut self.globals, false);
        }
        self.arena
            .promote_roots_to_stable(frame_roots, inplace_write_escaped);
        self.arena.truncate_to(arena_mark);
        self.arena.truncate_yard_to(yard_base);
        self.arena.truncate_handoff_to(handoff_mark);
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn finalize_parent_thin_return_to_caller(
        &mut self,
        arena_mark: u32,
        yard_base: u32,
        handoff_mark: u32,
        lane_mark: LaneMark,
        globals_dirty: bool,
        inplace_write_escaped: bool,
        frame_roots: &mut [NanValue],
    ) -> (bool, bool) {
        if globals_dirty {
            self.arena.promote_roots_to_stable(&mut self.globals, false);
        }

        let has_local_young = self.arena.young_len() > arena_mark as usize;
        let has_local_yard = self.arena.yard_len() > yard_base as usize;
        let has_local_handoff = self.arena.handoff_len() > handoff_mark as usize;

        if has_local_yard || has_local_handoff {
            return self.finalize_frame_return_to_caller(
                arena_mark,
                yard_base,
                handoff_mark,
                lane_mark,
                globals_dirty,
                inplace_write_escaped,
                frame_roots,
            );
        }

        // Parent-thin frames borrow the caller young lane on purpose.
        // If they stayed out of yard/handoff, their local young scratch can
        // simply remain in the caller region and die at the caller boundary.
        let _ = has_local_young;
        self.arena.truncate_yard_to(yard_base);
        self.arena.truncate_handoff_to(handoff_mark);
        (false, false)
    }

    pub(super) fn next_value_alloc_space(&self, code: &[u8], ip: usize) -> AllocSpace {
        if matches!(code.get(ip).copied(), Some(op) if op == TAIL_CALL_SELF || op == TAIL_CALL_KNOWN)
        {
            AllocSpace::Yard
        } else if self.frames.last().is_some_and(|frame| frame.parent_thin) {
            AllocSpace::Young
        } else if matches!(code.get(ip).copied(), Some(op) if op == RETURN) && self.frames.len() > 1
        {
            AllocSpace::Handoff
        } else {
            AllocSpace::Young
        }
    }

    /// Return without touching the arena at all.
    ///
    /// `inplace_write_escaped` deliberately does not appear here. This path
    /// drops nothing — no truncate, no compaction — so a reference into this
    /// frame's regions cannot go stale at this boundary whatever the frame
    /// wrote. What it also does not do is REPAIR one, so the obligation simply
    /// outlives the frame; `complete_frame_return` hands the flag to the caller
    /// so the boundary that does drop something still knows about it.
    pub(super) fn can_fast_return(&self, frame: &CallFrame) -> bool {
        if frame.parent_thin {
            // Parent-thin frames are allowed to grow the borrowed young lane;
            // the key fast-path condition is "no separate survivor lane work".
            return !frame.globals_dirty
                && !frame.yard_dirty
                && !frame.handoff_dirty
                && self.arena.yard_len() == frame.yard_mark as usize
                && self.arena.handoff_len() == frame.handoff_mark as usize;
        }

        frame.thin
            && !frame.globals_dirty
            && !frame.yard_dirty
            && !frame.handoff_dirty
            && self.arena.young_len() == frame.arena_mark as usize
            && self.arena.yard_len() == frame.yard_mark as usize
            && self.arena.handoff_len() == frame.handoff_mark as usize
    }

    pub(super) fn complete_frame_return(
        &mut self,
        frame: CallFrame,
        mut result: NanValue,
        caller_depth: usize,
    ) -> ReturnControl {
        // An escaping in-place write is an obligation on whichever boundary
        // eventually drops the region the written value lives in, and this
        // frame's boundary is not always that one. Hand it up unconditionally
        // rather than trying to work out which paths discharge it: where a
        // boundary really did rewrite the references, it already reports
        // `yard_dirty` / `handoff_dirty` to the caller, which withholds the
        // same fast return — so the inherited flag costs nothing there and is
        // load-bearing exactly where nothing else was reported.
        if frame.inplace_write_escaped
            && let Some(caller) = self.frames.last_mut()
        {
            caller.inplace_write_escaped = true;
        }

        if self.can_fast_return(&frame) {
            if let Some(profile) = self.profile.as_mut() {
                profile.record_return_path(&frame, ReturnPathProfileKind::Fast);
            }
            if self.frames.len() == caller_depth {
                return ReturnControl::Done(result);
            }

            let caller = self.frames.last().unwrap();
            return ReturnControl::Resume {
                result,
                fn_id: caller.fn_id,
                ip: caller.ip as usize,
                bp: caller.bp as usize,
            };
        }

        if self.can_fast_return_with_young_truncate(&frame, result) {
            if let Some(profile) = self.profile.as_mut() {
                profile.record_return_path(&frame, ReturnPathProfileKind::YoungTruncateFast);
            }
            self.arena.truncate_to(frame.arena_mark);
            if self.frames.len() == caller_depth {
                return ReturnControl::Done(result);
            }

            let caller = self.frames.last().unwrap();
            return ReturnControl::Resume {
                result,
                fn_id: caller.fn_id,
                ip: caller.ip as usize,
                bp: caller.bp as usize,
            };
        }

        if let Some(profile) = self.profile.as_mut() {
            profile.record_return_path(&frame, ReturnPathProfileKind::Slow);
        }

        if self.frames.len() == caller_depth {
            self.finalize_frame_return(
                frame.arena_mark,
                frame.yard_base,
                frame.handoff_mark,
                frame.lane_base,
                frame.globals_dirty,
                frame.inplace_write_escaped,
                std::slice::from_mut(&mut result),
            );
            if caller_depth == 0 {
                self.collect_stable_roots(std::slice::from_mut(&mut result));
            }
            return ReturnControl::Done(result);
        }

        if frame.parent_thin {
            let (yard_dirty, handoff_dirty) = self.finalize_parent_thin_return_to_caller(
                frame.arena_mark,
                frame.yard_base,
                frame.handoff_mark,
                frame.lane_base,
                frame.globals_dirty,
                frame.inplace_write_escaped,
                std::slice::from_mut(&mut result),
            );
            let caller = self.frames.last_mut().unwrap();
            caller.yard_dirty |= yard_dirty;
            caller.handoff_dirty |= handoff_dirty;
            return ReturnControl::Resume {
                result,
                fn_id: caller.fn_id,
                ip: caller.ip as usize,
                bp: caller.bp as usize,
            };
        }

        let (yard_dirty, handoff_dirty) = self.finalize_frame_return_to_caller(
            frame.arena_mark,
            frame.yard_base,
            frame.handoff_mark,
            frame.lane_base,
            frame.globals_dirty,
            frame.inplace_write_escaped,
            std::slice::from_mut(&mut result),
        );
        let caller = self.frames.last_mut().unwrap();
        caller.yard_dirty |= yard_dirty;
        caller.handoff_dirty |= handoff_dirty;
        ReturnControl::Resume {
            result,
            fn_id: caller.fn_id,
            ip: caller.ip as usize,
            bp: caller.bp as usize,
        }
    }
}
