// Copyright 2016 The Fancy Regex Authors.
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
// THE SOFTWARE.

//! Backtracking VM for implementing fancy regexes.
//!
//! Read <https://swtch.com/~rsc/regexp/regexp2.html> for a good introduction for how this works.
//!
//! The VM executes a sequence of instructions (a program) against an input string. It keeps track
//! of a program counter (PC) and an index into the string (IX). Execution can have one or more
//! threads.
//!
//! One of the basic instructions is `Lit`, which matches a string against the input. If it matches,
//! the PC advances to the next instruction and the IX to the position after the matched string.
//! If not, the current thread is stopped because it failed.
//!
//! If execution reaches an `End` instruction, the program is successful because a match was found.
//! If there are no more threads to execute, the program has failed to match.
//!
//! A very simple program for the regex `a`:
//!
//! ```text
//! 0: Lit("a")
//! 1: End
//! ```
//!
//! The `Split` instruction causes execution to split into two threads. The first thread is executed
//! with the current string index. If it fails, we reset the string index and resume execution with
//! the second thread. That is what "backtracking" refers to. In order to do that, we keep a stack
//! of threads (PC and IX) to try.
//!
//! Example program for the regex `ab|ac`:
//!
//! ```text
//! 0: Split(1, 4)
//! 1: Lit("a")
//! 2: Lit("b")
//! 3: Jmp(6)
//! 4: Lit("a")
//! 5: Lit("c")
//! 6: End
//! ```
//!
//! The `Jmp` instruction causes execution to jump to the specified instruction. In the example it
//! is needed to separate the two threads.
//!
//! Let's step through execution with that program for the input `ac`:
//!
//! 1. We're at PC 0 and IX 0
//! 2. `Split(1, 4)` means we save a thread with PC 4 and IX 0 for trying later
//! 3. Continue at `Lit("a")` which matches, so we advance IX to 1
//! 4. `Lit("b")` doesn't match at IX 1 (`"b" != "c"`), so the thread fails
//! 5. We continue with the previously saved thread at PC 4 and IX 0 (backtracking)
//! 6. Both `Lit("a")` and `Lit("c")` match and we reach `End` -> successful match (index 0 to 2)

use alloc::boxed::Box;
use alloc::string::String;
#[cfg(feature = "variable-lookbehinds")]
use alloc::sync::Arc;
use alloc::vec;
use alloc::vec::Vec;
use core::fmt;
use regex_automata::meta::Regex;
use regex_automata::util::look::LookMatcher;
use regex_automata::util::pool::Pool;
use regex_automata::util::primitives::NonMaxUsize;
use regex_automata::Anchored;
use regex_automata::Input;

#[cfg(feature = "variable-lookbehinds")]
pub(crate) type CachePoolFn = alloc::boxed::Box<
    dyn Fn() -> regex_automata::hybrid::dfa::Cache
        + Send
        + Sync
        + core::panic::UnwindSafe
        + core::panic::RefUnwindSafe,
>;

use crate::error::RuntimeError;
use crate::input::{Input as HaystackInput, RegexInput};
use crate::Assertion;
use crate::ByteSet;
use crate::BytesMode;
use crate::Error;
use crate::Formatter;
use crate::Result;
use crate::{codepoint_len, HardRegexRuntimeOptions};

/// Enable tracing of VM execution. Only for debugging/investigating.
const OPTION_TRACE: u32 = 1 << 0;
/// When iterating over all matches within a text (e.g. with `find_iter`), empty matches need to be
/// handled specially. If we kept matching at the same position, we'd never stop. So what we do
/// after we've had an empty match, is to advance the position where matching is attempted.
/// If `\G` is used in the pattern, that means it no longer matches. If we didn't tell the VM about
/// the fact that we skipped because of an empty match, it would still treat `\G` as matching. So
/// this option is for communicating that to the VM. Phew.
pub(crate) const OPTION_NOT_CONTINUED_FROM_PREVIOUS_MATCH: u32 = 1 << 1;
/// When this option is set, the VM will reject any match where the engine consumed no characters.
/// \K is ignored as part of this check - so empty matches can still be reported if the engine
/// consumed characters and then \K was used afterwards.
pub(crate) const OPTION_FIND_NOT_EMPTY: u32 = 1 << 2;
#[cfg(feature = "leftmost_longest")]
/// When set, the VM uses leftmost-longest match semantics instead of leftmost-first.
pub(crate) const OPTION_LEFTMOST_LONGEST: u32 = 1 << 3;

// TODO: make configurable
const MAX_STACK: usize = 1_000_000;

/// The repetition count to go on with after an iteration matched empty, or `None` to
/// leave the loop. Below the minimum, a body that reads its own captures runs every
/// required iteration. Any other body skips to the last one, but only after the first
/// iteration, as doing so later makes failing searches much slower.
fn count_after_empty_iteration(
    repcount: usize,
    lo: usize,
    reads_own_captures: bool,
) -> Option<usize> {
    if repcount >= lo {
        None
    } else if reads_own_captures {
        Some(repcount)
    } else if repcount == 1 {
        Some(lo - 1)
    } else {
        None
    }
}

/// Represents a range of capture groups by storing the first and last group numbers.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CaptureGroupRange(pub usize, pub usize);

impl CaptureGroupRange {
    /// Returns the start (first) group number.
    pub fn start(&self) -> usize {
        self.0
    }

    /// Returns the end (last) group number.
    pub fn end(&self) -> usize {
        self.1
    }

    /// Converts this range to an Option, returning None if start equals end (no capture groups).
    pub fn to_option_if_non_empty(self) -> Option<Self> {
        if self.start() == self.end() {
            None
        } else {
            Some(self)
        }
    }
}

/// Matches a single character class (e.g. `\d`, `[a-z]`, `\w`) without building
/// a regex-automata engine.
///
/// Most "fancy" patterns interleave plain character classes with the features
/// that force backtracking (look-around, back-references, ...). Each such class
/// would otherwise be compiled to a full delegated `meta::Regex` whose
/// construction (NFA + reverse NFA + lazy DFA) dominates both compile time and
/// memory — and which is then searched, anchored, once per character inside the
/// backtracking loop. Because a class matches exactly one codepoint/byte, we can
/// instead test membership directly here, which is cheaper to build *and* faster
/// to match than calling into the engine.
///
/// The ranges are taken verbatim from the `regex-syntax` `Hir` for the class
/// (sorted, non-overlapping, and already case-folded / Unicode-expanded), so the
/// matched set is identical to what the delegated engine would accept.
#[derive(Clone, PartialEq, Eq)]
pub enum CharClassMatcher {
    /// Match one Unicode scalar value against inclusive `char` ranges. Used in
    /// Unicode bytes mode, where the haystack is valid UTF-8.
    Codepoint {
        ranges: Box<[(char, char)]>,
        /// The ASCII members of `ranges`, for an O(1) test on ASCII bytes
        /// (the common case) instead of a binary search over the ranges.
        ascii: ByteSet,
        name: Option<String>,
    },
    /// Match one byte against inclusive byte ranges. Used in ASCII bytes mode
    /// (and for ASCII-only `(?-u:...)` classes).
    Byte {
        ranges: Box<[(u8, u8)]>,
        /// All members of `ranges` as a bitmap; `ranges` is kept for the
        /// first-set analysis at compile time.
        set: ByteSet,
        name: Option<String>,
    },
}

impl CharClassMatcher {
    pub(crate) fn codepoint(ranges: Box<[(char, char)]>, name: Option<String>) -> Self {
        let mut ascii = ByteSet::default();
        for &(lo, hi) in ranges.iter() {
            if lo as u32 >= 0x80 {
                break;
            }
            for b in (lo as u32)..=(hi as u32).min(0x7f) {
                ascii.insert(b as u8);
            }
        }
        CharClassMatcher::Codepoint {
            ranges,
            ascii,
            name,
        }
    }

    pub(crate) fn byte(ranges: Box<[(u8, u8)]>, name: Option<String>) -> Self {
        let mut set = ByteSet::default();
        for &(lo, hi) in ranges.iter() {
            for b in lo..=hi {
                set.insert(b);
            }
        }
        CharClassMatcher::Byte { ranges, set, name }
    }
}

impl fmt::Debug for CharClassMatcher {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(ref name) = match self {
            CharClassMatcher::Codepoint { name, .. } => name,
            CharClassMatcher::Byte { name, .. } => name,
        } {
            match self {
                CharClassMatcher::Codepoint { .. } => write!(f, "Codepoint {}", name),
                CharClassMatcher::Byte { .. } => write!(f, "Byte {}", name),
            }
        } else {
            match self {
                CharClassMatcher::Codepoint { ranges, .. } => {
                    f.debug_tuple("Codepoint").field(ranges).finish()
                }
                CharClassMatcher::Byte { ranges, .. } => {
                    f.debug_tuple("Byte").field(ranges).finish()
                }
            }
        }
    }
}

impl CharClassMatcher {
    /// If the character at `ix` is in the class, returns the number of bytes it
    /// occupies (so the caller can advance). Returns `None` on no match or at the
    /// end of input.
    #[inline]
    fn match_len<S: HaystackInput + ?Sized>(&self, s: &S, ix: usize) -> Option<usize> {
        let bytes = s.as_bytes();
        if ix >= bytes.len() {
            return None;
        }
        match self {
            CharClassMatcher::Byte { set, .. } => {
                if set.contains(bytes[ix]) {
                    Some(1)
                } else {
                    None
                }
            }
            CharClassMatcher::Codepoint { ranges, ascii, .. } => {
                if bytes[ix] < 0x80 {
                    return if ascii.contains(bytes[ix]) {
                        Some(1)
                    } else {
                        None
                    };
                }
                let len = codepoint_len(bytes[ix]);
                let end = ix + len;
                if end > bytes.len() {
                    return None;
                }
                // The haystack is valid UTF-8 in Unicode mode, so this decodes the
                // codepoint; the `?` is a safety net for an unexpected boundary.
                let c = core::str::from_utf8(&bytes[ix..end]).ok()?.chars().next()?;
                if range_contains(ranges, c) {
                    Some(len)
                } else {
                    None
                }
            }
        }
    }

    fn match_len_bounded<S: HaystackInput + ?Sized>(
        &self,
        s: &S,
        ix: usize,
        end_limit: usize,
    ) -> Option<usize> {
        let len = self.match_len(s, ix)?;
        (ix + len <= end_limit).then_some(len)
    }
}

/// A zero-width assertion inside a [`ClassSeqMatcher`], replicating the
/// corresponding `regex-automata` `Look` exactly: positions are absolute in
/// the haystack (a delegated engine checks them against the full haystack, not
/// the search span, and never sees fancy-regex's input assertion overrides).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SeqLook {
    /// `\A`: at absolute position 0.
    Start,
    /// `\z`: at the end of the haystack.
    End,
    /// `(?m:^)`: at position 0 or right after a `\n`.
    StartLF,
    /// `(?m:$)`: at the end of the haystack or right before a `\n`.
    EndLF,
}

impl SeqLook {
    fn matches(self, bytes: &[u8], ix: usize) -> bool {
        match self {
            SeqLook::Start => ix == 0,
            SeqLook::End => ix == bytes.len(),
            SeqLook::StartLF => ix == 0 || bytes[ix - 1] == b'\n',
            SeqLook::EndLF => ix == bytes.len() || bytes[ix] == b'\n',
        }
    }
}

/// One element of a [`ClassSeqMatcher`] sequence.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum SeqElem {
    /// A zero-width assertion.
    Look(SeqLook),
    /// An exact literal, compared byte-wise (case-insensitivity has already
    /// been resolved into classes/alternations by Hir translation).
    Lit(Box<[u8]>),
    /// A single character class.
    Class(CharClassMatcher),
    /// A repetition of a character class. Valid as the final element of the
    /// sequence, or earlier when the class is disjoint from the effective
    /// first-character set of everything that can follow it (checked at build
    /// time): a maximal-munch loop is then exactly equivalent to the engine —
    /// giving characters back would put the next element on a character of
    /// this class, which by disjointness can never match. Lazy repetitions are
    /// only accepted in effectively final position, where consuming exactly
    /// `min` reproduces an anchored engine search.
    ClassRepeat {
        class: CharClassMatcher,
        min: u32,
        max: Option<u32>,
        greedy: bool,
    },
    /// Start of the capture group with this delegate-local index (1-based, in
    /// order of appearance — exactly how a delegated engine numbers them).
    GroupStart(u32),
    /// End of the capture group with this delegate-local index.
    GroupEnd(u32),
    /// An optional sub-sequence (`X?`), the only branching construct. The
    /// inner sequence is restricted to literals, classes and group markers,
    /// so each branch is deterministic; trying take-then-skip (greedy) or
    /// skip-then-take (lazy) reproduces the engine's leftmost-first semantics
    /// exactly.
    Optional { elems: Box<[SeqElem]>, greedy: bool },
}

/// Maximum engine-style capture slots a [`ClassSeqMatcher`] tracks (slots 0/1
/// are unused, then two per group): up to 7 capture groups. Fragments with
/// more groups fall back to a delegated engine.
pub(crate) const CLASS_SEQ_MAX_SLOTS: usize = 16;

/// Capture slots recorded while matching a sequence, laid out like a
/// delegated engine's slots: group `g` at `[2g]`/`[2g + 1]`. `Copy` so branch
/// rollback in [`ClassSeqMatcher::run`] is a plain assignment.
pub(crate) type SeqSlots = [Option<usize>; CLASS_SEQ_MAX_SLOTS];

/// A delegated fragment that is a plain sequence of literals and character
/// classes, matched natively by the VM instead of being delegated to a
/// `meta::Regex` engine.
///
/// Such fragments are extremely common as branches of alternations in
/// lookbehinds (e.g. `[^\w]return`) and as whitespace runs (`\s*`), and
/// building an engine per fragment dominates compile time. Matching is
/// deterministic — each element either consumes a fixed amount or fails, and
/// the trailing repetition consumes maximally (greedy) or minimally (lazy) —
/// which is exactly what the anchored, atomic delegate search would return.
#[derive(Clone, PartialEq, Eq)]
pub struct ClassSeqMatcher {
    elems: Box<[SeqElem]>,
    /// The fancy-regex group numbers the local groups map to, like
    /// `Delegate::capture_groups`. `None` when the fragment has no groups.
    capture_groups: Option<CaptureGroupRange>,
    /// The delegate pattern this replaces, for debug output.
    pattern: String,
    /// When true, matching is constrained to `match_range.end` (match 0 body);
    /// when false (lookaround or hoisted trailing lookahead), matching may
    /// inspect through `haystack.len()`.
    bounded: bool,
}

impl fmt::Debug for ClassSeqMatcher {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "ClassSeq {}", self.pattern)
    }
}

impl ClassSeqMatcher {
    pub(crate) fn new(
        elems: Box<[SeqElem]>,
        capture_groups: Option<CaptureGroupRange>,
        pattern: String,
        bounded: bool,
    ) -> Self {
        ClassSeqMatcher {
            elems,
            capture_groups,
            pattern,
            bounded,
        }
    }

    pub(crate) fn capture_groups(&self) -> Option<CaptureGroupRange> {
        self.capture_groups
    }

    /// If the sequence matches at `ix`, returns the number of bytes consumed
    /// (the same end position the delegated engine's anchored search would
    /// report) and fills `slots` with the local group spans. Returns `None`
    /// on no match.
    fn match_len<S: HaystackInput + ?Sized>(
        &self,
        s: &S,
        ix: usize,
        match_range_end: usize,
        slots: &mut SeqSlots,
    ) -> Option<usize> {
        let end_limit = if self.bounded {
            match_range_end
        } else {
            s.len()
        };
        if ix > end_limit {
            return None;
        }
        Self::run(&self.elems, s, ix, end_limit, slots).map(|end| end - ix)
    }

    /// Returns `true` when the sequence certainly fails at `ix`: its first
    /// consuming element cannot match there. `false` means "may match".
    fn fails_at<S: HaystackInput + ?Sized>(&self, s: &S, ix: usize) -> bool {
        for elem in self.elems.iter() {
            match elem {
                SeqElem::GroupStart(_) | SeqElem::GroupEnd(_) => {}
                SeqElem::Class(class) => return class.match_len(s, ix).is_none(),
                SeqElem::ClassRepeat { class, min, .. } if *min >= 1 => {
                    return class.match_len(s, ix).is_none()
                }
                _ => return false,
            }
        }
        false
    }

    /// Matches `elems` at `pos`, returning the end position. The only choice
    /// points are `Optional` elements (their inner sequences are
    /// deterministic), so this is bounded backtracking: greedy tries
    /// take-then-skip, lazy skip-then-take — leftmost-first, like the engine.
    /// `slots` is `Copy`, so a failed branch restores it by assignment.
    fn run<S: HaystackInput + ?Sized>(
        elems: &[SeqElem],
        s: &S,
        mut pos: usize,
        end_limit: usize,
        slots: &mut SeqSlots,
    ) -> Option<usize> {
        let bytes = s.as_bytes();
        for (i, elem) in elems.iter().enumerate() {
            match elem {
                SeqElem::Look(look) => {
                    if !look.matches(bytes, pos) {
                        return None;
                    }
                }
                SeqElem::GroupStart(g) => {
                    slots[*g as usize * 2] = Some(pos);
                }
                SeqElem::GroupEnd(g) => {
                    slots[*g as usize * 2 + 1] = Some(pos);
                }
                SeqElem::Optional {
                    elems: inner,
                    greedy,
                } => {
                    let rest = &elems[i + 1..];
                    let snapshot = *slots;
                    if *greedy {
                        if let Some(p) = Self::run(inner, s, pos, end_limit, slots) {
                            if let Some(end) = Self::run(rest, s, p, end_limit, slots) {
                                return Some(end);
                            }
                        }
                        *slots = snapshot;
                        return Self::run(rest, s, pos, end_limit, slots);
                    } else {
                        if let Some(end) = Self::run(rest, s, pos, end_limit, slots) {
                            return Some(end);
                        }
                        *slots = snapshot;
                        let p = Self::run(inner, s, pos, end_limit, slots)?;
                        return Self::run(rest, s, p, end_limit, slots);
                    }
                }
                SeqElem::Lit(lit) => {
                    let end = pos + lit.len();
                    if end > end_limit || bytes[pos..end] != lit[..] {
                        return None;
                    }
                    pos = end;
                }
                SeqElem::Class(class) => {
                    pos += class.match_len_bounded(s, pos, end_limit)?;
                }
                SeqElem::ClassRepeat {
                    class,
                    min,
                    max,
                    greedy,
                } => {
                    let mut count = 0u32;
                    let limit = if *greedy {
                        max.unwrap_or(u32::MAX)
                    } else {
                        *min
                    };
                    while count < limit {
                        match class.match_len_bounded(s, pos, end_limit) {
                            Some(len) => {
                                pos += len;
                                count += 1;
                            }
                            None => break,
                        }
                    }
                    if count < *min {
                        return None;
                    }
                }
            }
        }
        Some(pos)
    }
}

/// A case-insensitive literal, matched natively by the VM instead of being
/// delegated to a `meta::Regex` engine.
///
/// A case-insensitive alternation branch such as `(?i)abort` is a run of
/// literal characters; delegating each branch to its own engine makes build
/// cost scale with the number of branches. Like [`CharClassMatcher`],
/// membership can be tested directly: one sorted range set per original
/// character, holding its Unicode simple case-fold class (a singleton for
/// case-sensitive characters). The fold classes come from `regex-syntax`, so
/// the matched set is identical to what the delegated `(?i)` engine would
/// accept — including width-changing variants such as `k` ↔ U+212A KELVIN
/// SIGN, which is why matching advances codepoint by codepoint instead of
/// assuming the literal's own byte length.
///
/// Only built in Unicode bytes mode (the haystack is valid UTF-8).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CaseiLiteral {
    chars: Box<[FoldRanges]>,
}

/// The characters matching one literal character, as sorted inclusive ranges
/// (its simple case-fold class, or a singleton when case-sensitive).
pub(crate) type FoldRanges = Box<[(char, char)]>;

impl CaseiLiteral {
    pub(crate) fn new(chars: Box<[FoldRanges]>) -> Self {
        CaseiLiteral { chars }
    }

    /// If the literal matches at `ix`, returns the matched byte length (which
    /// can differ from the literal's own length under folding). `None` on no
    /// match or end of input.
    fn match_len<S: HaystackInput + ?Sized>(&self, s: &S, ix: usize) -> Option<usize> {
        let bytes = s.as_bytes();
        let mut pos = ix;
        for ranges in self.chars.iter() {
            if pos >= bytes.len() {
                return None;
            }
            let len = codepoint_len(bytes[pos]);
            let end = pos + len;
            if end > bytes.len() {
                return None;
            }
            // The haystack is valid UTF-8 in Unicode mode, so this decodes the
            // codepoint; the `?` is a safety net for an unexpected boundary.
            let c = core::str::from_utf8(&bytes[pos..end])
                .ok()?
                .chars()
                .next()?;
            if !range_contains(ranges.as_ref(), c) {
                return None;
            }
            pos = end;
        }
        Some(pos - ix)
    }
}

/// Binary-searches `ranges` (sorted, non-overlapping, inclusive) for `needle`.
#[inline]
fn range_contains<T: Ord + Copy>(ranges: &[(T, T)], needle: T) -> bool {
    ranges
        .binary_search_by(|&(lo, hi)| {
            if needle < lo {
                core::cmp::Ordering::Greater
            } else if needle > hi {
                core::cmp::Ordering::Less
            } else {
                core::cmp::Ordering::Equal
            }
        })
        .is_ok()
}

#[derive(Clone)]
/// Delegate matching to the regex crate
pub struct Delegate {
    /// The regex
    pub inner: Regex,
    /// The regex pattern as a string
    pub pattern: String,
    /// The range of capture groups. None if there are no capture groups.
    pub capture_groups: Option<CaptureGroupRange>,
    /// When true, constrain the anchored delegate search to `match_range.end`;
    /// when false (inside lookaround or after explicit group 0), allow matching
    /// through `haystack.len()`.
    pub(crate) bounded: bool,
}

impl core::fmt::Debug for Delegate {
    fn fmt(&self, f: &mut Formatter<'_>) -> core::fmt::Result {
        // Ensures it fails to compile if the struct changes
        let Self {
            inner: _,
            pattern,
            capture_groups,
            bounded: _,
        } = self;

        f.debug_struct("Delegate")
            .field("pattern", pattern)
            .field("capture_groups", capture_groups)
            .finish()
    }
}

/// Seek pre-filter: find the next plausible match position using a simplified approximation of the
/// pattern, then hand off to the backtracking VM at that position.
pub struct Seek {
    /// The compiled seek pre-filter regex (un-anchored, finds leftmost match).
    pub inner: Regex,
    /// The seek-pattern string (for debug display).
    pub pattern: String,
}

impl core::fmt::Debug for Seek {
    fn fmt(&self, f: &mut Formatter<'_>) -> core::fmt::Result {
        // Ensures it fails to compile if the struct changes
        let Self { inner: _, pattern } = self;

        f.debug_struct("Seek").field("pattern", pattern).finish()
    }
}

#[cfg(feature = "variable-lookbehinds")]
/// Delegate matching in reverse to regex-automata
pub struct ReverseBackwardsDelegate {
    /// The regex pattern as a string which will be matched in reverse, in a backwards direction
    pub pattern: String,
    /// The delegate regex to match backwards (wrapped in Arc for sharing)
    pub(crate) dfa: Arc<regex_automata::hybrid::dfa::DFA>,
    /// Cache pool for DFA searches
    pub(crate) cache_pool: Pool<regex_automata::hybrid::dfa::Cache, CachePoolFn>,
    /// The forward regex for capture group extraction
    pub(crate) capture_group_extraction_inner: Option<Regex>,
    /// The range of capture groups. None if there are no capture groups.
    pub capture_groups: Option<CaptureGroupRange>,
}

#[cfg(feature = "variable-lookbehinds")]
impl core::fmt::Debug for ReverseBackwardsDelegate {
    fn fmt(&self, f: &mut Formatter<'_>) -> core::fmt::Result {
        // Ensures it fails to compile if the struct changes
        let Self {
            pattern,
            dfa: _,
            cache_pool: _,
            capture_group_extraction_inner: _,
            capture_groups,
        } = self;

        f.debug_struct("ReverseBackwardsDelegate")
            .field("pattern", pattern)
            .field("capture_groups", capture_groups)
            .finish()
    }
}

#[cfg(feature = "variable-lookbehinds")]
/// Hard variable-length lookbehind: use a reverse DFA to find candidate start
/// positions, then verify each with the backtracking VM.
pub struct HardVariableLookbehind {
    /// Seek pattern used to build the reverse DFA (for debug display).
    pub pattern: String,
    /// Reverse DFA for finding candidate start positions.
    pub(crate) dfa: Arc<regex_automata::hybrid::dfa::DFA>,
    /// Cache pool for DFA searches.
    pub(crate) cache_pool: Pool<regex_automata::hybrid::dfa::Cache, CachePoolFn>,
    /// Slot containing the lookbehind end position (saved by the outer Save).
    pub end_pos_slot: usize,
    /// Slot holding the lookbehind end position on entry, and `end + 1 + i` once candidate `i`
    /// has been tried, so that the checkpoint branch continues with the next candidate.
    pub candidate_pos_slot: usize,
}

#[cfg(feature = "variable-lookbehinds")]
impl core::fmt::Debug for HardVariableLookbehind {
    fn fmt(&self, f: &mut Formatter<'_>) -> core::fmt::Result {
        let Self {
            pattern,
            dfa: _,
            cache_pool: _,
            end_pos_slot,
            candidate_pos_slot,
        } = self;

        f.debug_struct("HardVariableLookbehind")
            .field("pattern", pattern)
            .field("end_pos_slot", end_pos_slot)
            .field("candidate_pos_slot", candidate_pos_slot)
            .finish()
    }
}

/// Instruction of the VM.
#[derive(Debug)]
pub enum Insn {
    /// Successful end of program
    End,
    /// Match any character (including newline)
    Any,
    /// Match any character except for the line feed character (`\n`)
    AnyNoNL,
    /// Match any character except for a carriage return or line feed character (`\r` or `\n`)
    AnyNoCRLF,
    /// Assertions
    Assertion(Assertion),
    /// Match the literal string at the current index
    Lit(String),
    /// Match a literal byte sequence at the current index (used in bytes modes)
    LitBytes(Vec<u8>),
    /// Match a case-insensitive literal at the current index, without
    /// delegating to a regex-automata engine.
    LitCasei(CaseiLiteral),
    /// Match a single character class (e.g. `\d`, `[a-z]`) at the current index,
    /// without delegating to a regex-automata engine.
    CharClass(CharClassMatcher),
    /// Match a sequence of literals and character classes (e.g. `[^\w]return`,
    /// `\s*`) at the current index, without delegating to a regex-automata
    /// engine.
    ClassSeq(ClassSeqMatcher),
    /// Split execution into two threads. The two fields are positions of instructions. Execution
    /// first tries the first thread. If that fails, the second position is tried.
    Split(usize, usize),
    /// Like `Split`, but also updates `match_attempt_start` for `OPTION_FIND_NOT_EMPTY` tracking.
    /// Used exclusively for the unanchored search preamble.
    SplitUnanchored(usize, usize),
    /// Jump to instruction at position
    Jmp(usize),
    /// Invoke a shared subroutine by index.
    Call(usize),
    /// Restore the caller's temporary slots and resume after its call.
    Return(usize),
    /// Save the current string index into the specified slot
    Save(usize),
    /// Save `0` into the specified slot
    Save0(usize),
    /// Save the current string index into the specified capture group start slot if the capture group is empty
    /// or has already completed.
    SaveCaptureGroupStart(usize),
    /// Like `SaveCaptureGroupStart`, but first copy the group's previous capture to
    /// `previous` and `previous + 1`, for backrefs inside the group to read, and clear
    /// the end slot, so the group counts as open until it ends
    SaveCaptureGroupStartKeepPrevious {
        /// The capture group
        group: usize,
        /// The first of the two slots for the previous capture
        previous: usize,
    },
    /// Set the string index to the value that was saved in the specified slot
    Restore(usize),
    /// Repeat greedily (match as much as possible)
    RepeatGr {
        /// Minimum number of matches
        lo: usize,
        /// Maximum number of matches
        hi: usize,
        /// The instruction after the repeat
        next: usize,
        /// The slot for keeping track of the number of repetitions
        repeat: usize,
    },
    /// Repeat non-greedily (prefer matching as little as possible)
    RepeatNg {
        /// Minimum number of matches
        lo: usize,
        /// Maximum number of matches
        hi: usize,
        /// The instruction after the repeat
        next: usize,
        /// The slot for keeping track of the number of repetitions
        repeat: usize,
    },
    /// Repeat greedily and prevent infinite loops from empty matches
    RepeatEpsilonGr {
        /// Minimum number of matches
        lo: usize,
        /// The instruction after the repeat
        next: usize,
        /// The slot for keeping track of the number of repetitions
        repeat: usize,
        /// The slot for saving the previous IX to check if we had an empty match
        check: usize,
        /// Whether the body reads a capture group it sets itself
        reads_own_captures: bool,
    },
    /// Repeat non-greedily and prevent infinite loops from empty matches
    RepeatEpsilonNg {
        /// Minimum number of matches
        lo: usize,
        /// The instruction after the repeat
        next: usize,
        /// The slot for keeping track of the number of repetitions
        repeat: usize,
        /// The slot for saving the previous IX to check if we had an empty match
        check: usize,
        /// Whether the body reads a capture group it sets itself
        reads_own_captures: bool,
    },
    /// Negative look-around failed
    FailNegativeLookAround,
    /// Set IX back by the specified number of characters
    GoBack(usize),
    /// Verify the inner body of a hard variable lookbehind matched the
    /// expected span: if IX equals the saved end position, continue to the
    /// next instruction. Otherwise truncate any inner backtrack states and
    /// jump back to the `HardVariableLookbehind` instruction to try the next
    /// candidate.
    ReverseLookbehindPosCheck {
        /// Slot containing the expected end position.
        slot: usize,
        /// Candidate slot of the enclosing `HardVariableLookbehind` (see its `candidate_pos_slot`).
        candidate_pos_slot: usize,
        /// PC of the enclosing `HardVariableLookbehind` instruction.
        hard_lb_pc: usize,
    },
    /// Back reference to a group number to check
    Backref {
        /// The save slot representing the start of the capture group
        slot: usize,
        /// Whether the backref should be matched case insensitively
        casei: bool,
        /// Whether Unicode mode is enabled (affects case folding behavior)
        unicode: bool,
    },
    /// Begin of atomic group
    BeginAtomic,
    /// End of atomic group
    EndAtomic,
    /// Delegate matching to the regex crate
    Delegate(Delegate),
    /// Anchor to match at the position where the previous match ended
    ContinueFromPreviousMatchEnd {
        /// Whether this is at the start of the pattern (allowing early exit on failure)
        at_start: bool,
    },
    /// Continue only if the capture group whose start is in the given slot has already been
    /// populated as part of the match
    BackrefExistsCondition(usize),
    /// Immediately fail the current match attempt and trigger backtracking.
    /// This is used for backtracking control verbs like `(*FAIL)`.
    Fail,
    #[cfg(feature = "variable-lookbehinds")]
    /// Reverse lookbehind using regex-automata for variable-sized patterns
    BackwardsDelegate(ReverseBackwardsDelegate),
    #[cfg(feature = "variable-lookbehinds")]
    /// Hard variable-length lookbehind: reverse DFA finds candidate start positions,
    /// then the VM verifies each candidate.
    HardVariableLookbehind(HardVariableLookbehind),
    /// Absent repeater operator - matches if delegate does not match from current position
    AbsentRepeater(Delegate),
    /// Seek pre-filter: advance `ix` to the next position where the pattern could plausibly match,
    /// using an over-approximating regular expression.  Replaces the `SplitUnanchored` / `Any` /
    /// `Jmp` preamble for hard patterns when a useful seek approximation is available.
    ///
    /// Execution:
    /// 1. Search `s[ix..]` un-anchored for the seek regex.
    /// 2. If no match exists, return `None` immediately (the full pattern can never match).
    /// 3. Otherwise push a backtrack branch `(pc, next_seek_start)` where `next_seek_start` is
    ///    one codepoint past the match start (or end for zero-width matches), set
    ///    `match_attempt_start = m.start()`, and continue from `pc+1` with `ix = m.start()`.
    Seek(Seek),
    /// For compatibility with Oniguruma, which ignores empty matches at the end of the input
    /// if the previous character was a line break. So ^/$ and (?=) all fail to match, unless
    /// \z was used and matched at this position.
    RejectEmptyMatchAtEOFFollowingNewline,
}

/// Reusable per-run working memory: the backtracking [`State`] plus the slot
/// buffer used when calling delegated engines. Pooled on the [`Prog`] so that
/// repeated runs (every `find_iter` step, every `RegexSet` candidate
/// verification) don't re-allocate it; `run` resets it before use.
#[derive(Debug)]
struct Scratch {
    state: State,
    inner_slots: Vec<Option<NonMaxUsize>>,
}

fn new_scratch() -> Scratch {
    Scratch {
        state: State::new(0, MAX_STACK, 0),
        inner_slots: Vec::new(),
    }
}

#[derive(Debug)]
pub(crate) struct Subroutine {
    pub entry: usize,
    pub depth: usize,
    pub locals: Vec<usize>,
}

/// Sequence of instructions for the VM to execute.
#[derive(Debug)]
pub struct Prog {
    /// Instructions of the program
    pub body: Vec<Insn>,
    subroutines: Vec<Subroutine>,
    n_saves: usize,
    /// How the VM advances positions: byte-level (Ascii) vs codepoint-level (Unicode/UnicodeBytes).
    bytes_mode: BytesMode,
    /// Whether Unicode word rules are in effect for word-boundary assertions.
    /// Must match the `unicode` flag used by the delegated sub-engines.
    unicode: bool,
    /// A pattern compatible with a DFA which can be used to seek to candidate positions where the real/full pattern might match
    pub(crate) seek_pattern: String,
    scratch_pool: Pool<Scratch, fn() -> Scratch>,
    /// Maximum number of bytes this pattern can match. When `leftmost_longest` is enabled and a match
    /// of this length is found, no longer match is possible, so backtracking can stop early.
    pub max_size: usize,
    /// For the standard `SplitUnanchored` / `Any` / `Jmp` preamble: its pc and
    /// the number of characters a `GoBack` before the first checked
    /// instruction steps back (0 if none), and the pc of the first instruction
    /// after it that can fail (reached only through instructions that cannot
    /// fail, apart from that `GoBack`). See [`first_insn_fails`].
    /// `None` turns the check off, for example with `optimize(false)`.
    pub(crate) unanchored_first: Option<(usize, usize, usize)>,
}

impl Prog {
    pub(crate) fn new(
        body: Vec<Insn>,
        subroutines: Vec<Subroutine>,
        n_saves: usize,
        bytes_mode: BytesMode,
        unicode: bool,
        seek_pattern: String,
        max_size: usize,
    ) -> Prog {
        let unanchored_first = find_unanchored_first(&body);
        Prog {
            body,
            subroutines,
            unanchored_first,
            n_saves,
            bytes_mode: match bytes_mode {
                BytesMode::UnicodeBytes if !unicode => BytesMode::Unicode,
                _ => bytes_mode,
            },
            unicode,
            seek_pattern,
            scratch_pool: Pool::new(new_scratch),
            max_size,
        }
    }

    #[doc(hidden)]
    pub(crate) fn debug_print(&self, writer: &mut Formatter<'_>) -> core::fmt::Result {
        for (i, insn) in self.body.iter().enumerate() {
            writeln!(writer, "{:3}: {:?}", i, insn)?;
        }
        Ok(())
    }
}

#[derive(Debug)]
struct Branch {
    pc: usize,
    ix: usize,
    nsave: usize,
}

#[derive(Debug)]
struct Save {
    slot: usize,
    value: usize,
}

#[derive(Debug)]
struct State {
    /// Saved values indexed by slot. Mostly indices to s, but can be repeat values etc.
    /// Always contains the saves of the current state.
    saves: Vec<usize>,
    /// Stack of backtrack branches.
    stack: Vec<Branch>,
    /// Old saves (slot, value)
    oldsave: Vec<Save>,
    /// Number of saves at the end of `oldsave` that need to be restored to `saves` on pop
    nsave: usize,
    explicit_sp: usize,
    /// Maximum size of the stack. If the size would be exceeded during execution, a `StackOverflow`
    /// error is raised.
    max_stack: usize,
    #[allow(dead_code)]
    options: u32,
    /// Reusable buffer for `backtrack_cut`'s slot dedup, kept to avoid
    /// allocating on every atomic-group exit.
    cut_scratch: Vec<usize>,
    #[cfg(feature = "leftmost_longest")]
    /// Reusable buffer for the leftmost-longest best-saves snapshot. Kept
    /// across runs so that the hot backtrack path in `Insn::End` doesn't
    /// re-allocate a `Vec` every time a longer match is found.
    best_saves: Vec<usize>,
    #[cfg(feature = "leftmost_longest")]
    /// Whether `best_saves` holds a recorded best match. `best_match_len`
    /// alone can't carry this: a legitimate empty match records length 0,
    /// which is indistinguishable from "no match yet".
    best_match_set: bool,
    #[cfg(feature = "variable-lookbehinds")]
    /// Candidate start positions collected by a `HardVariableLookbehind`.
    hard_lb_candidates: Vec<usize>,
    #[cfg(feature = "variable-lookbehinds")]
    /// The pc of the `HardVariableLookbehind` and the end position that
    /// `hard_lb_candidates` were collected for.
    hard_lb_candidates_for: Option<(usize, usize)>,
}

// Each element in the stack conceptually represents the entire state
// of the machine: the pc (index into prog), the index into the
// string, and the entire vector of saves. However, copying the save
// vector on every push/pop would be inefficient, so instead we use a
// copy-on-write approach for each slot within the save vector. The
// top `nsave` elements in `oldsave` represent the delta from the
// current machine state to the top of stack.

impl State {
    fn new(n_saves: usize, max_stack: usize, options: u32) -> State {
        State {
            saves: vec![usize::MAX; n_saves],
            stack: Vec::new(),
            oldsave: Vec::new(),
            nsave: 0,
            explicit_sp: n_saves,
            max_stack,
            options,
            cut_scratch: Vec::new(),
            #[cfg(feature = "leftmost_longest")]
            best_saves: Vec::new(),
            #[cfg(feature = "leftmost_longest")]
            best_match_set: false,
            #[cfg(feature = "variable-lookbehinds")]
            hard_lb_candidates: Vec::new(),
            #[cfg(feature = "variable-lookbehinds")]
            hard_lb_candidates_for: None,
        }
    }

    /// Reset for a fresh run, keeping the allocated buffers.
    fn reset(&mut self, n_saves: usize, options: u32) {
        self.saves.clear();
        self.saves.resize(n_saves, usize::MAX);
        self.stack.clear();
        self.oldsave.clear();
        self.nsave = 0;
        self.explicit_sp = n_saves;
        self.options = options;
        #[cfg(feature = "leftmost_longest")]
        {
            // Mirror `saves` length so the reusable best-saves snapshot
            // buffer never needs to grow on the hot backtrack path.
            self.best_saves.clear();
            self.best_saves.resize(n_saves, usize::MAX);
            self.best_match_set = false;
        }
        #[cfg(feature = "variable-lookbehinds")]
        {
            self.hard_lb_candidates.clear();
            self.hard_lb_candidates_for = None;
        }
    }

    // push a backtrack branch
    fn push(&mut self, pc: usize, ix: usize) -> Result<()> {
        if self.stack.len() < self.max_stack {
            let nsave = self.nsave;
            self.stack.push(Branch { pc, ix, nsave });
            self.nsave = 0;
            self.trace_stack("push");
            Ok(())
        } else {
            Err(Error::RuntimeError(RuntimeError::StackOverflow))
        }
    }

    // pop a backtrack branch
    fn pop(&mut self) -> (usize, usize) {
        for _ in 0..self.nsave {
            let Save { slot, value } = self.oldsave.pop().unwrap();
            self.saves[slot] = value;
        }
        let Branch { pc, ix, nsave } = self.stack.pop().unwrap();
        self.nsave = nsave;
        self.trace_stack("pop");
        (pc, ix)
    }

    fn save(&mut self, slot: usize, val: usize) {
        for i in 0..self.nsave {
            // could avoid this iteration with some overhead; worth it?
            if self.oldsave[self.oldsave.len() - i - 1].slot == slot {
                // already saved, just update
                self.saves[slot] = val;
                return;
            }
        }
        self.oldsave.push(Save {
            slot,
            value: self.saves[slot],
        });
        self.nsave += 1;
        self.saves[slot] = val;

        #[cfg(feature = "std")]
        if self.options & OPTION_TRACE != 0 {
            println!("saves: {:?}", self.saves);
        }
    }

    /// Starts the next iteration of a repeat that checks for empty iterations, and
    /// returns how many ran before it, or `None` if the loop ends here.
    fn start_epsilon_iteration(
        &mut self,
        ix: usize,
        lo: usize,
        repeat: usize,
        check: usize,
        reads_own_captures: bool,
    ) -> Option<usize> {
        let mut repcount = self.get(repeat);
        // `check` holds where the previous iteration of this run started
        if repcount > 0 && self.get(check) == ix {
            repcount = count_after_empty_iteration(repcount, lo, reads_own_captures)?;
        }
        self.save(repeat, repcount + 1);
        self.save(check, ix);
        Some(repcount)
    }

    fn get(&self, slot: usize) -> usize {
        self.saves[slot]
    }

    // push a value onto the explicit stack; note: the entire contents of
    // the explicit stack is saved and restored on backtrack.
    fn stack_push(&mut self, val: usize) {
        if self.saves.len() == self.explicit_sp {
            self.saves.push(self.explicit_sp + 1);
        }
        let explicit_sp = self.explicit_sp;
        let sp = self.get(explicit_sp);
        if self.saves.len() == sp {
            self.saves.push(val);
        } else {
            self.save(sp, val);
        }
        self.save(explicit_sp, sp + 1);
    }

    // pop a value from the explicit stack
    fn stack_pop(&mut self) -> usize {
        let explicit_sp = self.explicit_sp;
        let sp = self.get(explicit_sp) - 1;
        let result = self.get(sp);
        self.save(explicit_sp, sp);
        result
    }

    /// Get the current number of backtrack branches
    fn backtrack_count(&self) -> usize {
        self.stack.len()
    }

    /// Discard backtrack branches that were pushed since the call to `backtrack_count`.
    ///
    /// What we want:
    /// * Keep the current `saves` as they are
    /// * Only keep `count` backtrack branches on `stack`, discard the rest
    /// * Keep the first `oldsave` for each slot, discard the rest (multiple pushes might have
    ///   happened with saves to the same slot)
    fn backtrack_cut(&mut self, count: usize) {
        if self.stack.len() == count {
            // no backtrack branches to discard, all good
            return;
        }
        // start and end indexes of old saves for the branch we're cutting to
        let (oldsave_start, oldsave_end) = {
            let mut end = self.oldsave.len() - self.nsave;
            for &Branch { nsave, .. } in &self.stack[count + 1..] {
                end -= nsave;
            }
            let start = end - self.stack[count].nsave;
            (start, end)
        };
        // The seen-slot set is a plain Vec with linear lookup: per-branch save
        // counts are small, and this avoids allocating on every atomic-group
        // exit (the buffer is reused across calls).
        let mut saved = core::mem::take(&mut self.cut_scratch);
        saved.clear();
        // keep all the old saves of our branch (they're all for different slots)
        for &Save { slot, .. } in &self.oldsave[oldsave_start..oldsave_end] {
            saved.push(slot);
        }
        let mut oldsave_ix = oldsave_end;
        // for other old saves, keep them only if they're for a slot that we haven't saved yet
        for ix in oldsave_end..self.oldsave.len() {
            let Save { slot, .. } = self.oldsave[ix];
            let new_slot = !saved.contains(&slot);
            if new_slot {
                saved.push(slot);
                // put the save we want to keep (ix) after the ones we already have (oldsave_ix)
                // note that it's fine if the indexes are the same (then swapping is a no-op)
                self.oldsave.swap(oldsave_ix, ix);
                oldsave_ix += 1;
            }
        }
        self.stack.truncate(count);
        self.oldsave.truncate(oldsave_ix);
        self.nsave = oldsave_ix - oldsave_start;
        self.cut_scratch = saved;
    }

    #[inline]
    #[allow(unused_variables)]
    fn trace_stack(&self, operation: &str) {
        #[cfg(feature = "std")]
        if self.options & OPTION_TRACE != 0 {
            println!("stack after {}: {:?}", operation, self.stack);
        }
    }
}

fn codepoint_len_at<S: HaystackInput + ?Sized>(s: &S, ix: usize) -> usize {
    // In `UnicodeBytes` mode the haystack may end in a truncated UTF-8 sequence, so
    // never step past its end.
    codepoint_len(s.as_bytes()[ix]).min(s.len() - ix)
}

fn valid_len_at<S: HaystackInput + ?Sized>(s: &S, ix: usize) -> usize {
    let bytes = &s.as_bytes()[ix..ix + codepoint_len_at(s, ix)];
    core::str::from_utf8(bytes).map_or(1, str::len)
}

#[cold]
fn prev_valid_ix<S: HaystackInput + ?Sized>(s: &S, ix: usize) -> usize {
    (ix.saturating_sub(4)..ix)
        .rfind(|&prev| s.is_char_boundary(prev))
        .filter(|&prev| prev + valid_len_at(s, prev) == ix)
        .unwrap_or(ix - 1)
}

/// Returns the number of bytes to advance forward from `ix`, respecting the bytes mode.
/// In `Ascii` mode, always advances 1 byte. In `Unicode`/`UnicodeBytes` mode, advances
/// by the full codepoint length at `ix`.
#[inline]
fn advance_one<S: HaystackInput + ?Sized>(s: &S, ix: usize, bytes_mode: BytesMode) -> usize {
    match bytes_mode {
        BytesMode::Ascii => 1,
        BytesMode::UnicodeBytes if s.as_bytes()[ix] >= 0x80 => valid_len_at(s, ix),
        _ => codepoint_len_at(s, ix),
    }
}

/// Returns the previous position before `ix`, respecting the bytes mode.
/// In `Ascii` mode, simply returns `ix - 1`. In `Unicode`/`UnicodeBytes` mode,
/// skips backward over UTF-8 continuation bytes.
#[inline]
fn prev_ix<S: HaystackInput + ?Sized>(s: &S, ix: usize, bytes_mode: BytesMode) -> usize {
    match bytes_mode {
        BytesMode::Ascii => ix - 1,
        BytesMode::UnicodeBytes if s.as_bytes()[ix - 1] >= 0x80 => prev_valid_ix(s, ix),
        _ => s.prev_codepoint_ix(ix),
    }
}

#[inline]
fn matches_literal<S: HaystackInput + ?Sized>(
    s: &S,
    ix: usize,
    end: usize,
    literal: &[u8],
) -> bool {
    // Compare as bytes because the literal might be a single byte char whereas ix
    // points to a multibyte char. Comparing with str would result in an error like
    // "byte index N is not a char boundary".
    end <= s.len() && &s.as_bytes()[ix..end] == literal
}

/// Matches the text at `ix` against `literal` under Unicode simple case folding, one
/// character at a time. Returns the end of the matched text, which can have a different
/// length in bytes than `literal` (e.g. `k` and KELVIN SIGN U+212A).
fn matches_literal_casei_unicode<S: HaystackInput + ?Sized>(
    s: &S,
    ix: usize,
    literal: &str,
) -> Option<usize> {
    let bytes = s.as_bytes();
    let mut end = ix;
    for l in literal.chars() {
        // Decode only the next character, the rest of the haystack doesn't need to be valid
        let next = end + codepoint_len(*bytes.get(end)?);
        let t = core::str::from_utf8(bytes.get(end..next)?)
            .ok()?
            .chars()
            .next()?;
        let equal = t == l
            || if t.is_ascii() && l.is_ascii() {
                t.eq_ignore_ascii_case(&l)
            } else {
                chars_fold_equal(t, l)
            };
        if !equal {
            return None;
        }
        end = next;
    }
    Some(end)
}

/// Whether two codepoints are equal under Unicode simple case folding — the
/// same equivalence a case-insensitive engine literal uses.
fn chars_fold_equal(a: char, b: char) -> bool {
    use regex_syntax::hir::{ClassUnicode, ClassUnicodeRange};
    let mut class = ClassUnicode::new([ClassUnicodeRange::new(a, a)]);
    match class.try_case_fold_simple() {
        Ok(()) => class
            .ranges()
            .iter()
            .any(|r| r.start() <= b && b <= r.end()),
        // Case-folding tables unavailable (regex-syntax built without
        // unicode-case): exact comparison already failed, so no match.
        Err(_) => false,
    }
}

/// Matches the text at `ix` against `literal` case insensitively. Returns the end of the
/// matched text, which can have a different length in bytes than `literal` when Unicode
/// case folding relates characters with UTF-8 encodings of different lengths.
fn matches_literal_casei<S: HaystackInput + ?Sized>(
    s: &S,
    ix: usize,
    literal: &[u8],
    unicode: bool,
) -> Option<usize> {
    let end = ix + literal.len();
    if matches_literal(s, ix, end, literal) {
        return Some(end);
    }
    if unicode {
        if let Ok(lit_str) = core::str::from_utf8(literal) {
            if !s.is_char_boundary(ix) {
                return None;
            }
            return matches_literal_casei_unicode(s, ix, lit_str);
        }
    }
    if end > s.len() || !s.is_char_boundary(ix) || !s.is_char_boundary(end) {
        return None;
    }
    let text_bytes = &s.as_bytes()[ix..end];
    // ASCII-only case folding: if content is not ASCII, no match
    (text_bytes.is_ascii() && literal.is_ascii() && text_bytes.eq_ignore_ascii_case(literal))
        .then_some(end)
}

/// Matches the text at `ix` against `literal`, comparing the characters after mapping them
/// with `fold`. Returns the end of the matched text, which can have a different length in
/// bytes than `literal`.
fn matches_literal_folded<S: HaystackInput + ?Sized>(
    s: &S,
    ix: usize,
    literal: &[u8],
    fold: fn(char) -> char,
) -> Option<usize> {
    let end = ix + literal.len();
    if matches_literal(s, ix, end, literal) {
        return Some(end);
    }
    let bytes = s.as_bytes();
    let mut end = ix;
    for l in core::str::from_utf8(literal).ok()?.chars() {
        // Decode only the next character, the rest of the haystack doesn't need to be valid
        let next = end + codepoint_len(*bytes.get(end)?);
        let t = core::str::from_utf8(bytes.get(end..next)?).ok()?;
        if fold(t.chars().next()?) != fold(l) {
            return None;
        }
        end = next;
    }
    Some(end)
}

/// Helper function to store capture group positions from inner_slots into state.
/// This is used by both Delegate and BackwardsDelegate instructions.
#[inline]
fn store_capture_groups(
    state: &mut State,
    inner_slots: &[Option<NonMaxUsize>],
    range: CaptureGroupRange,
    skip_earlier_captures: bool,
) {
    let start_group = range.start();
    let end_group = range.end();
    for i in 0..(end_group - start_group) {
        let slot = (start_group + i) * 2;
        if let Some(start) = inner_slots[(i + 1) * 2] {
            let end = inner_slots[(i + 1) * 2 + 1].unwrap();

            let mut save = !skip_earlier_captures;
            if skip_earlier_captures {
                let existing_start = state.get(slot);
                let existing_end = state.get(slot + 1);
                save = (start.get() >= existing_start || existing_start == usize::MAX)
                    && (end.get() >= existing_end || existing_end == usize::MAX);
            }
            if save {
                state.save(slot, start.get());
                state.save(slot + 1, end.get());
            }
        }
    }
}

#[cfg(feature = "leftmost_longest")]
#[inline]
fn apply_best_saves(
    saves: &mut Vec<usize>,
    best_saves: &mut Vec<usize>,
    best_match_set: bool,
) -> bool {
    if best_match_set && !best_saves.is_empty() {
        // Restore `saves` to the best snapshot. `saves` may have grown past
        // the snapshot length via atomic-group explicit-stack pushes during
        // subsequent match attempts (or shrunk back); `resize` handles both
        // directions without reallocating when capacity already suffices. This
        // is on the hot backtrack path, so the scalar resize avoids an
        // allocation.
        saves.resize(best_saves.len(), usize::MAX);
        saves.copy_from_slice(best_saves);
        true
    } else {
        false
    }
}

/// Finds the standard unanchored preamble (`SplitUnanchored(3, 1)`, `Any`,
/// `Jmp(0)`) at the start of the program and the first instruction after it
/// that can fail, if every instruction before that one only records state
/// (which a failed attempt undoes on backtrack), except for at most one
/// `GoBack`. The compiler emits this preamble first, so only the first
/// instruction is checked: a program that starts with `Seek` or is anchored
/// returns at once.
fn find_unanchored_first(body: &[Insn]) -> Option<(usize, usize, usize)> {
    let split_pc = 0;
    let Some(&Insn::SplitUnanchored(x, y)) = body.first() else {
        return None;
    };
    if y != split_pc + 1
        || x != split_pc + 3
        || !matches!(body.get(y), Some(Insn::Any))
        || !matches!(body.get(y + 1), Some(Insn::Jmp(t)) if *t == split_pc)
    {
        return None;
    }
    let mut pc = x;
    let mut go_back = None;
    loop {
        match body.get(pc)? {
            Insn::Save(_) | Insn::SaveCaptureGroupStart(_) | Insn::BeginAtomic => pc += 1,
            Insn::GoBack(count) if go_back.is_none() => {
                go_back = Some(*count);
                pc += 1;
            }
            Insn::CharClass(_) | Insn::ClassSeq(_) | Insn::Lit(_) | Insn::LitBytes(_) => {
                return Some((split_pc, go_back.unwrap_or(0), pc))
            }
            _ => return None,
        }
    }
}

/// Returns `true` when `insn` (one accepted by [`find_unanchored_first`])
/// certainly fails at `ix` after stepping back `go_back` characters, exactly
/// as executing the `GoBack` and the instruction in the VM would.
fn first_insn_fails<S: HaystackInput + ?Sized>(
    insn: &Insn,
    s: &S,
    mut ix: usize,
    go_back: usize,
    bytes_mode: BytesMode,
) -> bool {
    for _ in 0..go_back {
        if ix == 0 {
            return true;
        }
        ix = prev_ix(s, ix, bytes_mode);
    }
    match insn {
        Insn::CharClass(matcher) => matcher.match_len(s, ix).is_none(),
        Insn::ClassSeq(matcher) => matcher.fails_at(s, ix),
        Insn::Lit(val) => !matches_literal(s, ix, ix + val.len(), val.as_bytes()),
        Insn::LitBytes(bytes) => !matches_literal(s, ix, ix + bytes.len(), bytes),
        _ => false,
    }
}

/// Run the program with trace printing for debugging.
pub fn run_trace(prog: &Prog, s: &str, pos: usize) -> Result<Option<Vec<usize>>> {
    run(
        prog,
        &RegexInput::new(s).from_pos(pos),
        OPTION_TRACE,
        &HardRegexRuntimeOptions::default(),
    )
}

/// Run the program with default options.
pub fn run_default(prog: &Prog, s: &str, pos: usize) -> Result<Option<Vec<usize>>> {
    run(
        prog,
        &RegexInput::new(s).from_pos(pos),
        0,
        &HardRegexRuntimeOptions::default(),
    )
}

/// Run the program with options, returning the full saves vector on a match.
pub(crate) fn run<S: HaystackInput + ?Sized>(
    prog: &Prog,
    input: &RegexInput<'_, S>,
    option_flags: u32,
    options: &HardRegexRuntimeOptions,
) -> Result<Option<Vec<usize>>> {
    // The clone is the one allocation the caller keeps (it owns the captures).
    run_with(prog, input, option_flags, options, |state| {
        state.saves.clone()
    })
}

/// Run the program with options, returning only the overall match span.
///
/// Unlike [`run`], nothing is moved out of the pooled scratch, so `is_match`,
/// `find`, `find_iter`, and RegexSet verification are allocation-free per call
/// (after buffers have grown to steady state).
pub(crate) fn run_spans<S: HaystackInput + ?Sized>(
    prog: &Prog,
    input: &RegexInput<'_, S>,
    option_flags: u32,
    options: &HardRegexRuntimeOptions,
) -> Result<Option<(usize, usize)>> {
    run_with(prog, input, option_flags, options, |state| {
        (state.get(0), state.get(1))
    })
}

/// How many times the haystack may be read by seeking before a search goes on without it.
const SEEK_REREADS: usize = 8;

/// Run the program with options; `extract` pulls the result out of the final
/// state before the scratch returns to the pool.
#[allow(clippy::cognitive_complexity)]
fn run_with<S: HaystackInput + ?Sized, T>(
    prog: &Prog,
    input: &RegexInput<'_, S>,
    option_flags: u32,
    options: &HardRegexRuntimeOptions,
    extract: impl FnOnce(&State) -> T,
) -> Result<Option<T>> {
    if input.is_done() {
        return Ok(None);
    }
    let haystack = input.haystack();
    let pos = input.effective_start();
    let match_range = input.get_range();
    let mut scratch_guard = prog.scratch_pool.get();
    let Scratch { state, inner_slots } = &mut *scratch_guard;
    state.reset(prog.n_saves, option_flags);
    inner_slots.clear();
    let look_matcher = LookMatcher::new();
    #[cfg(feature = "std")]
    if option_flags & OPTION_TRACE != 0 {
        println!("pos\tinstruction");
    }
    let mut backtrack_count = 0;
    // The bytes that the seek's candidates span. They overlap when a candidate is long and fails.
    let mut seek_read = 0;
    let mut pc = 0;
    let mut ix = pos;
    let mut slash_z_matched = false;
    let mut match_attempt_start = pos;
    #[cfg(feature = "leftmost_longest")]
    let leftmost_longest = option_flags & OPTION_LEFTMOST_LONGEST != 0;
    #[cfg(feature = "leftmost_longest")]
    let mut best_match_len = 0;
    loop {
        // break from this loop to fail, causes stack to pop
        'fail: loop {
            #[cfg(feature = "std")]
            if option_flags & OPTION_TRACE != 0 {
                println!("{}\t{} {:?}", ix, pc, prog.body[pc]);
            }
            match prog.body[pc] {
                Insn::End => {
                    // save of end position into slot 1 is now done
                    // with an explicit group; we might want to
                    // optimize that.
                    //state.saves[1] = ix;
                    #[cfg(feature = "std")]
                    if option_flags & OPTION_TRACE != 0 {
                        println!("saves: {:?}", state.saves);
                    }
                    // Reject the match if it is empty and the flag to do so is enabled.
                    // `match_attempt_start` is set by `SplitUnanchored` each time the unanchored
                    // preamble begins a new match attempt at a fresh position, so this correctly
                    // rejects empty matches regardless of where in the haystack the attempt starts.
                    if option_flags & OPTION_FIND_NOT_EMPTY != 0 && ix == match_attempt_start {
                        break 'fail;
                    }
                    if let Some(&slot1) = state.saves.get(1) {
                        // With some features like keep out (\K), the match start can be after
                        // the match end. Cap the start to <= end.
                        if state.get(0) > slot1 {
                            state.save(0, slot1);
                        }
                    }
                    if state.get(0) < match_range.start || state.get(1) > match_range.end {
                        break 'fail;
                    }
                    #[cfg(feature = "leftmost_longest")]
                    if leftmost_longest {
                        let match_len = state.get(1) - state.get(0);
                        if !state.best_match_set || match_len > best_match_len {
                            // Reuse the pooled `best_saves` buffer instead of
                            // re-allocating on every longer match. This is on
                            // the hot backtrack path, so the scalar copy avoids
                            // both an allocation and a `Vec::clone`'s capacity
                            // bookkeeping. `saves` may have grown past the
                            // snapshot length via atomic-group explicit-stack
                            // pushes, so resize the buffer to match on demand
                            // (rare; only when an atomic group is in scope).
                            let best = &mut state.best_saves;
                            best.resize(state.saves.len(), usize::MAX);
                            for (d, s) in best.iter_mut().zip(state.saves.iter()) {
                                *d = *s;
                            }
                            best_match_len = match_len;
                            state.best_match_set = true;
                        }
                        if best_match_len == prog.max_size {
                            return Ok(Some(extract(state)));
                        }
                        break 'fail;
                    }
                    return Ok(Some(extract(state)));
                }
                Insn::Any => {
                    if ix < haystack.len() {
                        ix += advance_one(haystack, ix, prog.bytes_mode);
                    } else {
                        break 'fail;
                    }
                }
                Insn::AnyNoNL => {
                    if ix < haystack.len() && haystack.as_bytes()[ix] != b'\n' {
                        ix += advance_one(haystack, ix, prog.bytes_mode);
                    } else {
                        break 'fail;
                    }
                }
                Insn::AnyNoCRLF => {
                    if ix < haystack.len()
                        && haystack.as_bytes()[ix] != b'\r'
                        && haystack.as_bytes()[ix] != b'\n'
                    {
                        ix += advance_one(haystack, ix, prog.bytes_mode);
                    } else {
                        break 'fail;
                    }
                }
                Insn::Lit(ref val) => {
                    let ix_end = ix + val.len();
                    if !matches_literal(haystack, ix, ix_end, val.as_bytes()) {
                        break 'fail;
                    }
                    ix = ix_end
                }
                Insn::LitBytes(ref bytes) => {
                    let ix_end = ix + bytes.len();
                    if !matches_literal(haystack, ix, ix_end, bytes) {
                        break 'fail;
                    }
                    ix = ix_end
                }
                Insn::LitCasei(ref lit) => match lit.match_len(haystack, ix) {
                    Some(len) => ix += len,
                    None => break 'fail,
                },
                Insn::CharClass(ref matcher) => match matcher.match_len(haystack, ix) {
                    Some(len) => ix += len,
                    None => break 'fail,
                },
                Insn::ClassSeq(ref matcher) => {
                    let mut seq_slots: SeqSlots = [None; CLASS_SEQ_MAX_SLOTS];
                    match matcher.match_len(haystack, ix, match_range.end, &mut seq_slots) {
                        Some(len) => {
                            // Store group spans exactly like a captures
                            // Delegate does (see store_capture_groups): local
                            // group g + 1 maps to fancy group start + g.
                            if let Some(range) = matcher.capture_groups() {
                                for g in 0..(range.end() - range.start()) {
                                    if let (Some(start), Some(end)) =
                                        (seq_slots[(g + 1) * 2], seq_slots[(g + 1) * 2 + 1])
                                    {
                                        state.save((range.start() + g) * 2, start);
                                        state.save((range.start() + g) * 2 + 1, end);
                                    }
                                }
                            }
                            ix += len;
                        }
                        None => break 'fail,
                    }
                }
                Insn::Assertion(assertion) => {
                    if !match assertion {
                        Assertion::StartText => input
                            .start_text_override()
                            .and_then(|value| {
                                options.allow_input_assertion_overrides.then_some(value)
                            })
                            .unwrap_or_else(|| look_matcher.is_start(haystack.as_bytes(), ix)),
                        Assertion::EndText => {
                            let matched = input
                                .end_text_override()
                                .and_then(|value| {
                                    options.allow_input_assertion_overrides.then_some(value)
                                })
                                .unwrap_or_else(|| look_matcher.is_end(haystack.as_bytes(), ix));
                            slash_z_matched |= matched;
                            matched
                        }
                        Assertion::EndTextIgnoreTrailingNewlines { crlf } => {
                            let bytes = haystack.as_bytes();
                            let matched = if ix == bytes.len() {
                                // At the end of string
                                true
                            } else if crlf {
                                // In CRLF mode, trailing \r\n pairs and bare \n are ignored
                                bytes[ix..].iter().all(|&b| b == b'\n' || b == b'\r')
                            } else {
                                // Check if all remaining bytes are newlines
                                bytes[ix..].iter().all(|&b| b == b'\n')
                            };
                            slash_z_matched |= matched;
                            matched
                        }
                        Assertion::StartLine { crlf: false } => {
                            look_matcher.is_start_lf(haystack.as_bytes(), ix)
                        }
                        Assertion::StartLine { crlf: true } => {
                            look_matcher.is_start_crlf(haystack.as_bytes(), ix)
                        }
                        Assertion::StartLineOniguruma { crlf: false } => {
                            look_matcher.is_start_lf(haystack.as_bytes(), ix)
                                && !(ix > 0 && ix == haystack.len())
                        }
                        Assertion::StartLineOniguruma { crlf: true } => {
                            look_matcher.is_start_crlf(haystack.as_bytes(), ix)
                                && !(ix > 0 && ix == haystack.len())
                        }
                        Assertion::EndLine { crlf: false } => {
                            look_matcher.is_end_lf(haystack.as_bytes(), ix)
                        }
                        Assertion::EndLine { crlf: true } => {
                            look_matcher.is_end_crlf(haystack.as_bytes(), ix)
                        }
                        Assertion::LeftWordBoundary => {
                            if prog.unicode {
                                look_matcher
                                    .is_word_start_unicode(haystack.as_bytes(), ix)
                                    .unwrap()
                            } else {
                                look_matcher.is_word_start_ascii(haystack.as_bytes(), ix)
                            }
                        }
                        Assertion::RightWordBoundary => {
                            if prog.unicode {
                                look_matcher
                                    .is_word_end_unicode(haystack.as_bytes(), ix)
                                    .unwrap()
                            } else {
                                look_matcher.is_word_end_ascii(haystack.as_bytes(), ix)
                            }
                        }
                        Assertion::LeftWordHalfBoundary => {
                            if prog.unicode {
                                look_matcher
                                    .is_word_start_half_unicode(haystack.as_bytes(), ix)
                                    .unwrap()
                            } else {
                                look_matcher.is_word_start_half_ascii(haystack.as_bytes(), ix)
                            }
                        }
                        Assertion::RightWordHalfBoundary => {
                            if prog.unicode {
                                look_matcher
                                    .is_word_end_half_unicode(haystack.as_bytes(), ix)
                                    .unwrap()
                            } else {
                                look_matcher.is_word_end_half_ascii(haystack.as_bytes(), ix)
                            }
                        }
                        Assertion::WordBoundary => {
                            if prog.unicode {
                                look_matcher
                                    .is_word_unicode(haystack.as_bytes(), ix)
                                    .unwrap()
                            } else {
                                look_matcher.is_word_ascii(haystack.as_bytes(), ix)
                            }
                        }
                        Assertion::NotWordBoundary => {
                            if prog.unicode {
                                look_matcher
                                    .is_word_unicode_negate(haystack.as_bytes(), ix)
                                    .unwrap()
                            } else {
                                look_matcher.is_word_ascii_negate(haystack.as_bytes(), ix)
                            }
                        }
                    } {
                        break 'fail;
                    }
                }
                Insn::Split(x, y) => {
                    state.push(y, ix)?;
                    pc = x;
                    continue;
                }
                Insn::SplitUnanchored(x, y) => {
                    #[cfg(feature = "leftmost_longest")]
                    if leftmost_longest
                        && apply_best_saves(
                            &mut state.saves,
                            &mut state.best_saves,
                            state.best_match_set,
                        )
                    {
                        return Ok(Some(extract(state)));
                    }
                    if ix > match_range.end {
                        return Ok(None);
                    }
                    // Skip start positions where the first consuming
                    // instruction fails, doing exactly what the VM would do
                    // for each: count the backtrack, then step `Any`.
                    #[cfg(feature = "leftmost_longest")]
                    let skip_ok = !leftmost_longest;
                    #[cfg(not(feature = "leftmost_longest"))]
                    let skip_ok = true;
                    if let Some((split_pc, go_back, first_pc)) = prog.unanchored_first {
                        if skip_ok
                            && split_pc == pc
                            && option_flags & OPTION_TRACE == 0
                            && !input.is_anchored()
                            && state.stack.is_empty()
                        {
                            let first = &prog.body[first_pc];
                            while first_insn_fails(first, haystack, ix, go_back, prog.bytes_mode) {
                                backtrack_count += 1;
                                if backtrack_count > options.backtrack_limit {
                                    return Err(Error::RuntimeError(
                                        RuntimeError::BacktrackLimitExceeded,
                                    ));
                                }
                                if ix >= haystack.len() {
                                    return Ok(None);
                                }
                                ix += advance_one(haystack, ix, prog.bytes_mode);
                                if ix > match_range.end {
                                    return Ok(None);
                                }
                            }
                        }
                    }
                    match_attempt_start = ix;
                    slash_z_matched = false;

                    if input.is_anchored() {
                        // Anchored mode: only try at the current position; do not push a
                        // backtrack branch for advancing to the next position.
                    } else {
                        state.push(y, ix)?;
                    }
                    pc = x;
                    continue;
                }
                Insn::Jmp(target) => {
                    pc = target;
                    continue;
                }
                Insn::Call(id) => {
                    let sub = &prog.subroutines[id];
                    // Uninitialized slots are usize::MAX. Store depth minus one
                    // so zero active calls needs no separate initialization.
                    let depth = state.get(sub.depth).wrapping_add(1);
                    if depth >= crate::compile::MAX_SUBROUTINE_RECURSION_DEPTH {
                        break 'fail;
                    }
                    state.save(sub.depth, depth);
                    // The explicit stack and save slots both roll back with a
                    // branch, even when backtracking into a returned call.
                    state.stack_push(pc + 1);
                    if depth != 0 {
                        for &slot in &sub.locals {
                            state.stack_push(state.get(slot));
                        }
                    }
                    pc = sub.entry;
                    continue;
                }
                Insn::Return(id) => {
                    let sub = &prog.subroutines[id];
                    let depth = state.get(sub.depth);
                    if depth != 0 {
                        for &slot in sub.locals.iter().rev() {
                            let value = state.stack_pop();
                            state.save(slot, value);
                        }
                    }
                    state.save(sub.depth, depth.wrapping_sub(1));
                    pc = state.stack_pop();
                    continue;
                }
                Insn::Save(slot) => state.save(slot, ix),
                Insn::Save0(slot) => state.save(slot, 0),
                Insn::SaveCaptureGroupStart(group) => {
                    let start_slot = group * 2;
                    // if the capture group's start slot is empty
                    // i.e. execution is not currently inside this capture group
                    // or the end slot for that capture group is complete
                    // then we save the current position in the capture group start slot
                    // and clear the end slot so nested/re-entrant calls see it as open
                    let (start, end) = (state.get(start_slot), state.get(start_slot + 1));
                    if start == usize::MAX || end != usize::MAX {
                        state.save(start_slot, ix);
                        state.save(start_slot + 1, usize::MAX);
                    }
                }
                Insn::SaveCaptureGroupStartKeepPrevious { group, previous } => {
                    let start_slot = group * 2;
                    let (start, end) = (state.get(start_slot), state.get(start_slot + 1));
                    if start == usize::MAX || end != usize::MAX {
                        state.save(previous, start);
                        state.save(previous + 1, end);
                        state.save(start_slot, ix);
                        state.save(start_slot + 1, usize::MAX);
                    }
                }
                Insn::Restore(slot) => ix = state.get(slot),
                Insn::RepeatGr {
                    lo,
                    hi,
                    next,
                    repeat,
                } => {
                    let repcount = state.get(repeat);
                    if repcount == hi {
                        pc = next;
                        continue;
                    }
                    state.save(repeat, repcount + 1);
                    if repcount >= lo {
                        state.push(next, ix)?;
                    }
                }
                Insn::RepeatNg {
                    lo,
                    hi,
                    next,
                    repeat,
                } => {
                    let repcount = state.get(repeat);
                    if repcount == hi {
                        pc = next;
                        continue;
                    }
                    state.save(repeat, repcount + 1);
                    if repcount >= lo {
                        state.push(pc + 1, ix)?;
                        pc = next;
                        continue;
                    }
                }
                Insn::RepeatEpsilonGr {
                    lo,
                    next,
                    repeat,
                    check,
                    reads_own_captures,
                } => {
                    let Some(repcount) =
                        state.start_epsilon_iteration(ix, lo, repeat, check, reads_own_captures)
                    else {
                        pc = next;
                        continue;
                    };
                    if repcount >= lo {
                        state.push(next, ix)?;
                    }
                }
                Insn::RepeatEpsilonNg {
                    lo,
                    next,
                    repeat,
                    check,
                    reads_own_captures,
                } => {
                    let Some(repcount) =
                        state.start_epsilon_iteration(ix, lo, repeat, check, reads_own_captures)
                    else {
                        pc = next;
                        continue;
                    };
                    if repcount >= lo {
                        state.push(pc + 1, ix)?;
                        pc = next;
                        continue;
                    }
                }
                Insn::GoBack(count) => {
                    for _ in 0..count {
                        if ix == 0 {
                            break 'fail;
                        }
                        ix = prev_ix(haystack, ix, prog.bytes_mode);
                    }
                }
                Insn::ReverseLookbehindPosCheck {
                    slot,
                    candidate_pos_slot: _,
                    hard_lb_pc: _,
                } => {
                    if ix == state.get(slot) {
                        // Inner instructions matched exactly up to the lookbehind end —
                        // success.  We deliberately do *not* clear the candidate list
                        // here: the candidate index has already advanced past the current
                        // candidate, so if the surrounding pattern later fails and
                        // backtracking pops our checkpoint, the next candidate will be
                        // tried instead of re-collecting and re-trying the same one —
                        // which would loop forever.
                        pc += 1;
                        continue;
                    } else {
                        // Inner instructions consumed the wrong span (ix !=
                        // end_pos).  Let normal backtracking explore alternatives
                        // within the inner expression.  When all inner states are
                        // exhausted, the checkpoint branch pushed by
                        // HardVariableLookbehind will be popped, redirecting
                        // to the next candidate with nsave properly restored.
                        break 'fail;
                    }
                }
                Insn::FailNegativeLookAround => {
                    // Reaching this instruction means that the body of the
                    // look-around matched. Because it's a *negative* look-around,
                    // that means the look-around itself should fail (not match).
                    // But before, we need to discard all the states that have
                    // been pushed with the look-around, because we don't want to
                    // explore them.
                    loop {
                        let (popped_pc, _) = state.pop();
                        if popped_pc == pc + 1 {
                            // We've reached the state that would jump us to
                            // after the look-around (in case the look-around
                            // succeeded). That means we popped enough states.
                            break;
                        }
                    }
                    break 'fail;
                }
                Insn::Backref {
                    slot,
                    casei,
                    unicode,
                } => {
                    let lo = state.get(slot);
                    if lo == usize::MAX {
                        // Referenced group hasn't matched, so the backref doesn't match either
                        break 'fail;
                    }
                    let hi = state.get(slot + 1);
                    if hi == usize::MAX {
                        // Referenced group hasn't matched, so the backref doesn't match either
                        break 'fail;
                    }
                    let ref_text = &haystack.as_bytes()[lo..hi];
                    let mut ix_end = ix + ref_text.len();
                    if let (true, Some(fold)) = (casei, options.backref_fold) {
                        match matches_literal_folded(haystack, ix, ref_text, fold) {
                            Some(end) => ix_end = end,
                            None => break 'fail,
                        }
                    } else if casei {
                        match matches_literal_casei(haystack, ix, ref_text, unicode) {
                            Some(end) => ix_end = end,
                            None => break 'fail,
                        }
                    } else if !matches_literal(haystack, ix, ix_end, ref_text) {
                        break 'fail;
                    }
                    ix = ix_end;
                }
                Insn::BackrefExistsCondition(slot) => {
                    let lo = state.get(slot);
                    if lo == usize::MAX {
                        // Referenced group hasn't matched, so the backref doesn't match either
                        break 'fail;
                    }
                }
                Insn::Fail => {
                    // Immediately fail and trigger backtracking
                    break 'fail;
                }
                #[cfg(feature = "variable-lookbehinds")]
                Insn::BackwardsDelegate(ReverseBackwardsDelegate {
                    ref dfa,
                    ref cache_pool,
                    pattern: _,
                    ref capture_group_extraction_inner,
                    capture_groups,
                }) => {
                    // Use regex-automata to search backwards from current position
                    let mut cache_guard = cache_pool.get();
                    let input = Input::new(haystack.as_bytes())
                        .anchored(Anchored::Yes)
                        .range(0..ix);

                    match dfa.try_search_rev(&mut cache_guard, &input) {
                        Ok(Some(match_result)) => {
                            // Update ix to the start position of the match
                            let match_start = match_result.offset();

                            if let Some(inner) = capture_group_extraction_inner {
                                if let Some(range) = capture_groups {
                                    // There are capture groups, need to search forward to populate them
                                    let forward_input = Input::new(haystack.as_bytes())
                                        .span(match_start..ix)
                                        .anchored(Anchored::Yes);
                                    inner_slots.resize((range.end() - range.start() + 1) * 2, None);

                                    if inner.search_slots(&forward_input, inner_slots).is_some() {
                                        // Store capture group positions, ignoring any whose range is earlier than what has been stored already
                                        store_capture_groups(state, inner_slots, range, true);
                                        ix = match_start;
                                    } else {
                                        break 'fail;
                                    }
                                } else {
                                    // No groups, just update ix to the match start
                                    ix = match_start;
                                }
                            } else {
                                // No groups, just update ix to the match start
                                ix = match_start;
                            }
                        }
                        _ => break 'fail,
                    }
                }
                #[cfg(feature = "variable-lookbehinds")]
                Insn::HardVariableLookbehind(HardVariableLookbehind {
                    ref dfa,
                    ref cache_pool,
                    ref end_pos_slot,
                    pattern: _,
                    ref candidate_pos_slot,
                }) => {
                    // Collect all candidate start positions where the seek pattern
                    // matches ending at the lookbehind end position. The list is kept
                    // for re-entries through the checkpoint branch, but another hard
                    // lookbehind (or this one at another position) may have replaced it
                    // in the meantime.
                    let end_pos = state.get(*end_pos_slot);
                    if state.hard_lb_candidates_for != Some((pc, end_pos)) {
                        state.hard_lb_candidates.clear();
                        state.hard_lb_candidates_for = Some((pc, end_pos));
                        let mut cache_guard = cache_pool.get();
                        let mut overlap_state =
                            regex_automata::hybrid::dfa::OverlappingState::start();
                        let input = Input::new(haystack.as_bytes())
                            .anchored(Anchored::Yes)
                            .range(0..end_pos);
                        loop {
                            if backtrack_count + state.hard_lb_candidates.len()
                                > options.backtrack_limit
                            {
                                break;
                            }
                            match dfa.try_search_overlapping_rev(
                                &mut cache_guard,
                                &input,
                                &mut overlap_state,
                            ) {
                                Ok(()) => match overlap_state.get_match() {
                                    Some(m) => state.hard_lb_candidates.push(m.offset()),
                                    None => break,
                                },
                                Err(_) => break,
                            }
                        }
                    }

                    // The candidate slot is `end_pos` on entry (saved just before this
                    // instruction) and `end_pos + 1 + i` once candidate `i` was tried.
                    let next = state.get(*candidate_pos_slot) - end_pos;
                    if let Some(&candidate) = state.hard_lb_candidates.get(next) {
                        state.save(*candidate_pos_slot, end_pos + 1 + next);
                        ix = candidate;
                        // Push a checkpoint branch: when all inner backtrack
                        // states are exhausted (via normal `break 'fail`
                        // backtracking), this branch is popped and re-enters
                        // HardVariableLookbehind to try the next candidate.
                        // The stored `nsave` ensures save-delta from the inner
                        // expression is properly restored.  This handles nested
                        // lookbehinds naturally — each level has its own
                        // checkpoint on the stack.
                        state.push(pc, candidate)?;
                        pc += 1;
                        continue;
                    } else {
                        // Exhausted all candidates.
                        break 'fail;
                    }
                }
                Insn::BeginAtomic => {
                    let count = state.backtrack_count();
                    state.stack_push(count);
                }
                Insn::EndAtomic => {
                    let count = state.stack_pop();
                    state.backtrack_cut(count);
                }
                Insn::Delegate(Delegate {
                    ref inner,
                    pattern: _,
                    capture_groups,
                    bounded,
                }) => {
                    let end_limit = if bounded {
                        match_range.end
                    } else {
                        haystack.len()
                    };
                    if ix > end_limit {
                        break 'fail;
                    }
                    let input = Input::new(haystack.as_bytes())
                        .span(ix..end_limit)
                        .anchored(Anchored::Yes);
                    if let Some(range) = capture_groups {
                        // Has capture groups, need to extract them
                        inner_slots.resize((range.end() - range.start() + 1) * 2, None);
                        if inner.search_slots(&input, inner_slots).is_some() {
                            // store the capture groups, no need to check current state to see if new values are further to the right
                            store_capture_groups(state, inner_slots, range, false);
                            ix = inner_slots[1].unwrap().get();
                        } else {
                            break 'fail;
                        }
                    } else {
                        // No groups, so we can use faster methods
                        match inner.search_half(&input) {
                            Some(m) => ix = m.offset(),
                            _ => break 'fail,
                        }
                    }
                }
                Insn::AbsentRepeater(ref delegate) => {
                    // The absent operator matches the shortest string not containing the delegate pattern
                    // We advance one character at a time, checking if delegate matches at each position
                    // If delegate matches, we've found the boundary and continue to next instruction
                    // If we reach end of string without delegate matching, we also continue

                    // Check if delegate matches at current position
                    let input = Input::new(haystack.as_bytes())
                        .span(ix..haystack.len())
                        .anchored(Anchored::Yes);
                    // capture groups in the delegate are always ignored, so we can use the quicker search_half method
                    let delegate_matches_here = delegate.inner.search_half(&input).is_some();

                    if delegate_matches_here {
                        // Delegate matches at current position - we've reached the boundary
                        // Continue to next instruction without consuming any characters
                        // Fall through via pc += 1 below
                    } else if ix < haystack.len() {
                        // Try advancing one character and checking again
                        state.push(pc + 1, ix)?;
                        ix += advance_one(haystack, ix, prog.bytes_mode);
                        // Stay at same pc to check delegate match at new position
                        continue;
                    } else {
                        // Reached end of string - delegate never matched, so we succeed
                        // Fall through via pc += 1 below
                    }
                }
                Insn::ContinueFromPreviousMatchEnd { at_start } => {
                    let at_previous_match_end = input
                        .continue_from_previous_match_end_override()
                        .and_then(|value| options.allow_input_assertion_overrides.then_some(value))
                        .unwrap_or(
                            ix == pos
                                && option_flags & OPTION_NOT_CONTINUED_FROM_PREVIOUS_MATCH == 0,
                        );
                    if !at_previous_match_end {
                        // If \G is at the start of the pattern, and we are performing a non-anchored
                        // search, then we can fail early instead of checking at each position in the
                        // haystack because \G will never match at any other position
                        if at_start
                            && state.stack.len() == 1
                            && !input.is_anchored()
                            && matches!(
                                prog.body.first(),
                                Some(Insn::SplitUnanchored(..) | Insn::Seek(_))
                            )
                        {
                            // The only item on the stack is from the SplitUnanchored (or Seek)
                            // instruction for non-anchored search. A program that starts with
                            // `\A` has no such instruction, so there the item is a branch of the
                            // pattern itself.
                            // We can safely return None immediately.
                            return Ok(None);
                        }
                        break 'fail;
                    }
                }
                Insn::Seek(Seek { ref inner, .. }) => {
                    #[cfg(feature = "leftmost_longest")]
                    if leftmost_longest
                        && apply_best_saves(
                            &mut state.saves,
                            &mut state.best_saves,
                            state.best_match_set,
                        )
                    {
                        return Ok(Some(extract(state)));
                    }
                    // A sentinel value greater than haystack.len() is pushed onto the backtrack stack
                    // when the seek found a zero-width match at end-of-string.  On re-entry with
                    // that sentinel, there are no more positions to try.
                    if ix > match_range.end {
                        return Ok(None);
                    }

                    if input.is_anchored() {
                        // Anchored mode: the idea is that since the many-DFA from the regex-set has
                        // already confirmed a candidate match starting at this position, there is no
                        // need to verify the seek pattern matches here. We also don't push any backtracking
                        // states and just continue on like a no-op.
                    } else if seek_read > SEEK_REREADS * haystack.len() {
                        // The seek reads the same text from each start anew, which is quadratic: try the rest
                        // of the starts one by one, as without a seek.
                        let next = if ix < haystack.len() {
                            ix + advance_one(haystack, ix, prog.bytes_mode)
                        } else {
                            haystack.len() + 1
                        };
                        state.push(pc, next)?;
                    } else {
                        // TODO: ideally we would be able to use .earliest(true) as an extra optimization
                        //       as we only care about the start of the match, but unfortunately this doesn't
                        //       always return the correct start position, perhaps a bug in regex-automata
                        let seek_input = Input::new(haystack.as_bytes()).span(ix..match_range.end);
                        match inner.search(&seek_input) {
                            None => return Ok(None),
                            Some(m) => {
                                seek_read += m.end() - ix;
                                // Compute the next position to retry the seek from on backtrack:
                                // one codepoint past the start of this match (or past the end for
                                // zero-width matches) so we make progress.
                                let next_seek_start = if m.start() == m.end() {
                                    if m.end() < haystack.len() {
                                        m.end() + advance_one(haystack, m.end(), prog.bytes_mode)
                                    } else {
                                        // Zero-width match at end-of-string.  Push a sentinel value
                                        // (haystack.len() + 1) so that if the main pattern fails and we
                                        // backtrack here, the `ix > haystack.len()` guard above returns None
                                        // immediately instead of looping.
                                        haystack.len() + 1
                                    }
                                } else {
                                    m.start() + advance_one(haystack, m.start(), prog.bytes_mode)
                                };
                                state.push(pc, next_seek_start)?;
                                ix = m.start();
                            }
                        }
                    }
                    match_attempt_start = ix;
                    slash_z_matched = false;
                    pc += 1;
                    continue;
                }
                Insn::RejectEmptyMatchAtEOFFollowingNewline => {
                    if ix == haystack.len()
                        && ix > 0
                        && matches_literal(haystack, ix - 1, ix, b"\n")
                        && !slash_z_matched
                        && match_attempt_start == ix
                    {
                        break 'fail;
                    }
                }
            }
            pc += 1;
        }
        #[cfg(feature = "std")]
        if option_flags & OPTION_TRACE != 0 {
            println!("fail");
        }
        // "break 'fail" goes here
        if state.stack.is_empty() {
            #[cfg(feature = "leftmost_longest")]
            if leftmost_longest
                && apply_best_saves(
                    &mut state.saves,
                    &mut state.best_saves,
                    state.best_match_set,
                )
            {
                return Ok(Some(extract(state)));
            }
            return Ok(None);
        }

        #[cfg(feature = "leftmost_longest")]
        if leftmost_longest
            && best_match_len == prog.max_size
            && apply_best_saves(
                &mut state.saves,
                &mut state.best_saves,
                state.best_match_set,
            )
        {
            return Ok(Some(extract(state)));
        }

        backtrack_count += 1;
        if backtrack_count > options.backtrack_limit {
            return Err(Error::RuntimeError(RuntimeError::BacktrackLimitExceeded));
        }

        let (newpc, newix) = state.pop();
        pc = newpc;
        ix = newix;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use quickcheck::{quickcheck, Arbitrary, Gen};

    #[test]
    fn casei_unicode_fold_equality() {
        // Whether `text` as a whole matches `literal`.
        fn fold_eq(text: &str, literal: &str) -> bool {
            matches_literal_casei_unicode(text, 0, literal) == Some(text.len())
        }

        // Same-case and simple-fold pairs match.
        assert!(fold_eq("ΑΛΦΑ", "αλφα"));
        assert!(fold_eq("σ", "ς"));
        // Fold orbits that cross scripts/blocks: ſ (U+017F) folds to s,
        // K (U+212A, Kelvin sign) folds to k, Å (U+212B, Angstrom sign)
        // folds to å.
        assert!(fold_eq("ſ", "s"));
        assert!(fold_eq("S", "ſ"));
        assert!(fold_eq("\u{212A}", "k"));
        assert!(fold_eq("\u{212B}", "å"));
        // Mixed ASCII/non-ASCII content.
        assert!(fold_eq("aΛb", "AλB"));
        // Simple folding does not include full case folding (ß ≠ ss).
        assert!(!fold_eq("straße", "STRASSE"));
        // Both strings must end together: a folded prefix is not a match.
        assert!(!fold_eq("sab", "ſa"));
        assert!(!fold_eq("ſa", "ſab"));
        assert!(!fold_eq("αα", "α"));

        // The matched text can differ in UTF-8 length from the literal.
        assert_eq!(matches_literal_casei_unicode("\u{212A}x", 0, "k"), Some(3));
        assert_eq!(matches_literal_casei_unicode("kx", 0, "\u{212A}"), Some(1));
        assert_eq!(matches_literal_casei_unicode("a\u{17F}", 1, "S"), Some(3));
        assert_eq!(matches_literal_casei_unicode("k", 0, "kk"), None);
    }

    #[test]
    fn state_push_pop() {
        let mut state = State::new(1, MAX_STACK, 0);

        state.push(0, 0).unwrap();
        state.push(1, 1).unwrap();
        assert_eq!(state.pop(), (1, 1));
        assert_eq!(state.pop(), (0, 0));
        assert!(state.stack.is_empty());

        state.push(2, 2).unwrap();
        assert_eq!(state.pop(), (2, 2));
        assert!(state.stack.is_empty());
    }

    #[test]
    #[cfg(feature = "variable-lookbehinds")]
    fn state_reset_clears_hard_lb_candidates() {
        // `reset` is called between matches on the shared scratch state, so
        // leftover candidate data from a previous hard lookbehind must not
        // leak into the next search.
        let mut state = State::new(2, MAX_STACK, 0);
        state.hard_lb_candidates.push(7);
        state.hard_lb_candidates.push(8);
        state.hard_lb_candidates_for = Some((3, 9));

        state.reset(2, 0);

        assert!(state.hard_lb_candidates.is_empty());
        assert_eq!(state.hard_lb_candidates_for, None);
        // saves are reset to the new length, as in the other reset paths.
        assert_eq!(state.get(0), usize::MAX);
        assert_eq!(state.get(1), usize::MAX);
    }

    #[test]
    fn state_save_override() {
        let mut state = State::new(1, MAX_STACK, 0);
        state.save(0, 10);
        state.push(0, 0).unwrap();
        state.save(0, 20);
        assert_eq!(state.pop(), (0, 0));
        assert_eq!(state.get(0), 10);
    }

    #[test]
    fn state_save_override_twice() {
        let mut state = State::new(1, MAX_STACK, 0);
        state.save(0, 10);
        state.push(0, 0).unwrap();
        state.save(0, 20);
        state.push(1, 1).unwrap();
        state.save(0, 30);

        assert_eq!(state.get(0), 30);
        assert_eq!(state.pop(), (1, 1));
        assert_eq!(state.get(0), 20);
        assert_eq!(state.pop(), (0, 0));
        assert_eq!(state.get(0), 10);
    }

    #[test]
    fn state_explicit_stack() {
        let mut state = State::new(1, MAX_STACK, 0);
        state.stack_push(11);
        state.stack_push(12);

        state.push(100, 101).unwrap();
        state.stack_push(13);
        assert_eq!(state.stack_pop(), 13);
        state.stack_push(14);
        assert_eq!(state.pop(), (100, 101));

        // Note: 14 is not there because it was pushed as part of the backtrack branch
        assert_eq!(state.stack_pop(), 12);
        assert_eq!(state.stack_pop(), 11);
    }

    #[test]
    fn state_backtrack_cut_simple() {
        let mut state = State::new(2, MAX_STACK, 0);
        state.save(0, 1);
        state.save(1, 2);

        let count = state.backtrack_count();

        state.push(0, 0).unwrap();
        state.save(0, 3);
        assert_eq!(state.backtrack_count(), 1);

        state.backtrack_cut(count);
        assert_eq!(state.backtrack_count(), 0);
        assert_eq!(state.get(0), 3);
        assert_eq!(state.get(1), 2);
    }

    #[test]
    fn state_backtrack_cut_complex() {
        let mut state = State::new(2, MAX_STACK, 0);
        state.save(0, 1);
        state.save(1, 2);

        state.push(0, 0).unwrap();
        state.save(0, 3);

        let count = state.backtrack_count();

        state.push(1, 1).unwrap();
        state.save(0, 4);
        state.push(2, 2).unwrap();
        state.save(1, 5);
        assert_eq!(state.backtrack_count(), 3);

        state.backtrack_cut(count);
        assert_eq!(state.backtrack_count(), 1);
        assert_eq!(state.get(0), 4);
        assert_eq!(state.get(1), 5);

        state.pop();
        assert_eq!(state.backtrack_count(), 0);
        // Check that oldsave were set correctly
        assert_eq!(state.get(0), 1);
        assert_eq!(state.get(1), 2);
    }

    #[derive(Clone, Debug)]
    enum Operation {
        Push,
        Pop,
        Save(usize, usize),
    }

    impl Arbitrary for Operation {
        fn arbitrary(g: &mut Gen) -> Self {
            match g.choose(&[0, 1, 2]) {
                Some(0) => Operation::Push,
                Some(1) => Operation::Pop,
                _ => Operation::Save(
                    *g.choose(&[0usize, 1, 2, 3, 4]).unwrap(),
                    usize::arbitrary(g),
                ),
            }
        }
    }

    fn check_saves_for_operations(operations: Vec<Operation>) -> bool {
        let slots = operations
            .iter()
            .map(|o| match o {
                &Operation::Save(slot, _) => slot + 1,
                _ => 0,
            })
            .max()
            .unwrap_or(0);
        if slots == 0 {
            // No point checking if there's no save instructions
            return true;
        }

        // Stack with the complete VM state (including saves)
        let mut stack = Vec::new();
        let mut saves = vec![usize::MAX; slots];

        let mut state = State::new(slots, MAX_STACK, 0);

        let mut expected = Vec::new();
        let mut actual = Vec::new();

        for operation in operations {
            match operation {
                Operation::Push => {
                    // We're not checking pc and ix later, so don't bother
                    // putting in random values.
                    stack.push((0, 0, saves.clone()));
                    state.push(0, 0).unwrap();
                }
                Operation::Pop => {
                    // Note that because we generate the operations randomly
                    // there might be more pops than pushes. So ignore a pop
                    // if the stack was empty.
                    if let Some((_, _, previous_saves)) = stack.pop() {
                        saves = previous_saves;
                        state.pop();
                    }
                }
                Operation::Save(slot, value) => {
                    saves[slot] = value;
                    state.save(slot, value);
                }
            }

            // Remember state of saves for checking later
            expected.push(saves.clone());
            let mut actual_saves = vec![usize::MAX; slots];
            for (i, item) in actual_saves.iter_mut().enumerate().take(slots) {
                *item = state.get(i);
            }
            actual.push(actual_saves);
        }

        expected == actual
    }

    quickcheck! {
        fn state_save_quickcheck(operations: Vec<Operation>) -> bool {
            check_saves_for_operations(operations)
        }
    }
}
