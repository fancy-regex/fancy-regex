// Copyright 2026 The Fancy Regex Authors.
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

//! Seek pre-filter: build a simplified approximation of a pattern used to
//! skip to plausible match positions before handing off to the backtracking VM.
//!
//! Every quantifier in the approximation is emitted lazily because we only care about
//! the start and being lazy doesn't change the result.
//!
//! The approximation is built as an [`Expr`], normalized/combined, then stringified.

use alloc::boxed::Box;
use alloc::string::String;
use alloc::vec;
use alloc::vec::Vec;

#[cfg(not(feature = "std"))]
use alloc::collections::BTreeMap as Map;
#[cfg(feature = "std")]
use std::collections::HashMap as Map;

use regex_syntax::hir::{Class, Hir, HirKind};

use crate::analyze::Info;
use crate::compile::MAX_SUBROUTINE_RECURSION_DEPTH;
use crate::to_hir::{parse_fragment, HirCtx};
use crate::{Absent, Assertion, Expr};

/// Cap on the number of nodes in the seek-pattern expression tree. Inlining a
/// backref/subroutine substitutes the referenced group's body, and when that body
/// transitively references the same group (e.g. `(\s+((\3|\4|\5)))?` where `\4`/`\5`
/// point at ancestors of the backref) the substitution branches at every level and,
/// bounded only by the recursion depth, can expand exponentially. Once the tree is
/// already this large, further inlining stops and a permissive placeholder is emitted
/// instead: the seek pattern only narrows candidate start positions and never decides
/// matches, so a less-selective approximation stays correct.
pub(crate) const MAX_SEEK_PATTERN_NODES: usize = 1024;

/// Build a lazy permissive size placeholder — `(?s:.)*?`, `(?s:.)+?`, or `(?s:.){N,}?`.
///
/// Used when a hard node cannot be represented in the seek pattern but has a known minimum
/// size.  The placeholder is an over-approximation that avoids false negatives: it admits any
/// run of characters of at least `min_size` length.
pub(crate) fn min_size_placeholder(min_size: usize) -> Expr {
    Expr::Repeat {
        child: Box::new(Expr::Any {
            newline: true,
            crlf: false,
        }),
        lo: min_size,
        hi: usize::MAX,
        greedy: false,
    }
}

#[derive(Clone, Copy)]
struct SeekBuildState {
    nodes: usize,
}

impl SeekBuildState {
    fn new() -> Self {
        SeekBuildState { nodes: 0 }
    }

    fn over_budget(&self) -> bool {
        self.nodes >= MAX_SEEK_PATTERN_NODES
    }

    fn bump(&mut self) {
        self.nodes = self.nodes.saturating_add(1);
    }
}

/// Options controlling which assertions are dropped when building a seek pattern.
#[derive(Clone, Copy, Default)]
pub(crate) struct SeekOptions {
    /// Drop positional anchors (`^`, `$`, `\Z`) from the inlined body.
    pub(crate) drop_positional_anchors: bool,
    /// Drop word-boundary assertions (`\b`, `\B`, half boundaries) from the inlined body.
    pub(crate) drop_word_boundaries: bool,
    /// Whether the seek pattern ends after this node, so that nothing else has to match there.
    pub(crate) at_pattern_end: bool,
}

impl SeekOptions {
    /// Options for a node which is followed by another part of the seek pattern.
    fn not_at_pattern_end(self) -> Self {
        SeekOptions {
            at_pattern_end: false,
            ..self
        }
    }
}

/// Returns `true` if the expression tree contains a positional anchor that depends on
/// absolute string position, which must not be evaluated at the wrong position when
/// inlining a group body for a backref/subroutine approximation.
pub(crate) fn expr_contains_positional_anchor(expr: &Expr) -> bool {
    match expr {
        Expr::Assertion(
            Assertion::StartText
            | Assertion::EndText
            | Assertion::EndTextIgnoreTrailingNewlines { .. }
            | Assertion::StartLine { .. }
            | Assertion::StartLineOniguruma { .. }
            | Assertion::EndLine { .. },
        ) => true,
        _ => expr.children_iter().any(expr_contains_positional_anchor),
    }
}

/// Build the seek-pattern approximation for `info` as an [`Expr`], then normalize/combine it.
///
/// Easy subtrees without capture groups are cloned verbatim unless they contain assertions that
/// must be stripped. Hard nodes are approximated so the result is safe to use as a prefilter
/// (it may admit extra positions, but must not reject positions where a match is possible):
/// - `Backref` / `SubroutineCall`: inline the referenced group's body (up to
///   [`MAX_SUBROUTINE_RECURSION_DEPTH`]). For backrefs, positional anchors and word boundaries are
///   dropped from the inlined body because a backref matches captured text, not a position. If
///   inlining is not possible, emit a permissive `(?s:.){min_size,}?` placeholder.
/// - `LookAround`, `KeepOut`, `ContinueFromPreviousMatchEnd`, `BacktrackingControlVerb`,
///   `BackrefExistsCondition`: dropped (zero-width).
/// - `Absent`: repeater approximated as `(?s:.*?)`, expression by its `exp` branch.
/// - `AtomicGroup` / `Group`: keep contents, discard the wrapper.
/// - `Conditional`: union of `(condition + true_branch)` and `false_branch`.
/// - `GeneralNewline`: explicit alternation accepted by regex-automata.
/// - `Assertion`: kept unless dropped (`drop_word_boundaries`, or backref inlining). `\Z` is
///   approximated as `\n*$` at the end of a forward seek pattern and dropped anywhere else, because
///   it doesn't consume the newlines: what follows it has to match at the same position.
///
/// `drop_word_boundaries` must be set when the seek pattern feeds a reverse DFA searching a
/// Unicode haystack — regex-automata cannot evaluate word boundaries in reverse on Unicode input.
/// It is left `false` for forward seeks, where only the bodies inlined for backrefs drop them.
pub(crate) fn build_seek_pattern<'a>(
    info: &Info<'a>,
    group_info_map: &Map<usize, &'a Info<'a>>,
    depth: usize,
    drop_word_boundaries: bool,
) -> Expr {
    let mut inlined_groups = Vec::new();
    let mut state = SeekBuildState::new();
    let expr = build_seek_pattern_impl(
        info,
        group_info_map,
        depth,
        &mut inlined_groups,
        SeekOptions {
            drop_positional_anchors: false,
            drop_word_boundaries,
            // A reverse DFA has to end its match at the position of the lookbehind, which can
            // be before the trailing newlines.
            at_pattern_end: !drop_word_boundaries,
        },
        &mut state,
    );
    normalize_seek_expr(expr)
}

/// Convenience: build and stringify the seek-pattern approximation.
pub(crate) fn build_seek_pattern_string<'a>(
    info: &Info<'a>,
    group_info_map: &Map<usize, &'a Info<'a>>,
    drop_word_boundaries: bool,
) -> String {
    seek_expr_to_string(&build_seek_pattern(
        info,
        group_info_map,
        0,
        drop_word_boundaries,
    ))
}

/// Stringify a (normalized) seek approximation [`Expr`].
pub(crate) fn seek_expr_to_string(expr: &Expr) -> String {
    let mut buf = String::new();
    expr.to_str(&mut buf, 0);
    buf
}

fn build_seek_pattern_impl<'a>(
    info: &Info<'a>,
    group_info_map: &Map<usize, &'a Info<'a>>,
    depth: usize,
    inlined_groups: &mut Vec<usize>,
    opts: SeekOptions,
    state: &mut SeekBuildState,
) -> Expr {
    if state.over_budget() {
        return min_size_placeholder(info.min_size);
    }
    state.bump();

    // Drop positional anchors at this node when requested (used when inlining for a backref).
    if opts.drop_positional_anchors {
        if let Expr::Assertion(
            Assertion::StartText
            | Assertion::EndText
            | Assertion::StartLine { .. }
            | Assertion::StartLineOniguruma { .. }
            | Assertion::EndLine { .. },
        ) = info.expr
        {
            return Expr::Empty;
        }
        // \Z is an odd one out: zero-width assertion, but for seeking it still needs to
        // consume trailing newlines.
        if let Expr::Assertion(Assertion::EndTextIgnoreTrailingNewlines { crlf }) = info.expr {
            return if *crlf {
                Expr::Delegate {
                    inner: String::from(r"[\r\n]*"),
                    casei: false,
                }
            } else {
                Expr::Delegate {
                    inner: String::from(r"\n*"),
                    casei: false,
                }
            };
        }
    }

    let has_capture_groups = info.start_group() != info.end_group();
    if !info.hard && !has_capture_groups {
        // Easy subtrees without capture groups can be cloned verbatim unless assertions must be
        // stripped while inlining (word boundaries for reverse Unicode seeks, or positional
        // anchors for backref bodies). Each scan is short-circuited by its option flag.
        let needs_assertion_strip = (opts.drop_word_boundaries
            && info.expr.has_descendant_or_self(|expr| {
                matches!(
                    expr,
                    Expr::Assertion(
                        Assertion::WordBoundary
                            | Assertion::NotWordBoundary
                            | Assertion::LeftWordBoundary
                            | Assertion::RightWordBoundary
                            | Assertion::LeftWordHalfBoundary
                            | Assertion::RightWordHalfBoundary
                    )
                )
            }))
            || (opts.drop_positional_anchors && expr_contains_positional_anchor(info.expr));
        if !needs_assertion_strip {
            return clone_expr(info.expr);
        }
        // Fall through to recurse and strip assertions as needed.
    }

    match info.expr {
        Expr::Empty | Expr::DefineGroup { .. } => Expr::Empty,
        Expr::Assertion(assertion) => match assertion {
            Assertion::EndTextIgnoreTrailingNewlines { .. } if !opts.at_pattern_end => Expr::Empty,
            Assertion::EndTextIgnoreTrailingNewlines { crlf: false } => Expr::Delegate {
                inner: String::from(r"\n*$"),
                casei: false,
            },
            Assertion::EndTextIgnoreTrailingNewlines { crlf: true } => Expr::Delegate {
                inner: String::from(r"[\r\n]*$"),
                casei: false,
            },
            Assertion::WordBoundary
            | Assertion::NotWordBoundary
            | Assertion::LeftWordBoundary
            | Assertion::RightWordBoundary
            | Assertion::LeftWordHalfBoundary
            | Assertion::RightWordHalfBoundary => {
                // The VM verifies boundaries omitted from a reverse seek DFA, which would
                // otherwise quit on non-ASCII input.
                if opts.drop_word_boundaries {
                    Expr::Empty
                } else {
                    Expr::Assertion(*assertion)
                }
            }
            Assertion::StartText
            | Assertion::EndText
            | Assertion::StartLine { .. }
            | Assertion::StartLineOniguruma { .. }
            | Assertion::EndLine { .. } => Expr::Assertion(*assertion),
        },
        Expr::Concat(_) => {
            let last = info.children.len().saturating_sub(1);
            let parts: Vec<Expr> = info
                .children
                .iter()
                .enumerate()
                .map(|(i, c)| {
                    let opts = if i == last {
                        opts
                    } else {
                        opts.not_at_pattern_end()
                    };
                    build_seek_pattern_impl(c, group_info_map, depth, inlined_groups, opts, state)
                })
                .collect();
            seq(parts)
        }
        Expr::Alt(_) => {
            let alts: Vec<Expr> = info
                .children
                .iter()
                .map(|c| {
                    build_seek_pattern_impl(c, group_info_map, depth, inlined_groups, opts, state)
                })
                .collect();
            alt(alts)
        }
        Expr::Group(_) => {
            // Drop the capture group wrapper; keep the contents.
            if info.children.is_empty() {
                Expr::Empty
            } else {
                build_seek_pattern_impl(
                    &info.children[0],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts,
                    state,
                )
            }
        }
        Expr::Repeat { lo, hi, .. } => {
            // Another iteration can follow, unless there is at most one.
            let opts = if *hi > 1 {
                opts.not_at_pattern_end()
            } else {
                opts
            };
            let child = if info.children.is_empty() {
                Expr::Empty
            } else {
                build_seek_pattern_impl(
                    &info.children[0],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts,
                    state,
                )
            };
            repeat(child, *lo, *hi, false)
        }
        Expr::Backref { group, casei }
        | Expr::BackrefWithRelativeRecursionLevel { group, casei, .. } => {
            // Inline the referenced group body; drop anchors and word boundaries because a backref
            // matches captured text, not a position. Relative recursion level is irrelevant for
            // seeking.
            if depth < MAX_SUBROUTINE_RECURSION_DEPTH && !state.over_budget() {
                if let Some(group_info) = group_info_map.get(group) {
                    if inlined_groups.contains(group) {
                        return min_size_placeholder(group_info.min_size);
                    }
                    if !group_info.children.is_empty() {
                        let child = &group_info.children[0];
                        inlined_groups.push(*group);
                        let inner = build_seek_pattern_impl(
                            child,
                            group_info_map,
                            depth + 1,
                            inlined_groups,
                            SeekOptions {
                                drop_positional_anchors: true,
                                drop_word_boundaries: true,
                                at_pattern_end: false,
                            },
                            state,
                        );
                        inlined_groups.pop();
                        return if *casei { wrap_casei(inner) } else { inner };
                    }
                    return Expr::Empty;
                }
            }
            min_size_placeholder(info.min_size)
        }
        Expr::SubroutineCall(target_group) => {
            if depth < MAX_SUBROUTINE_RECURSION_DEPTH && !state.over_budget() {
                if let Some(group_info) = group_info_map.get(target_group) {
                    if inlined_groups.contains(target_group) {
                        let placeholder_min = usize::from(group_info.min_size > 0);
                        return min_size_placeholder(placeholder_min);
                    }
                    if !group_info.children.is_empty() {
                        inlined_groups.push(*target_group);
                        let inner = build_seek_pattern_impl(
                            &group_info.children[0],
                            group_info_map,
                            depth + 1,
                            inlined_groups,
                            opts,
                            state,
                        );
                        inlined_groups.pop();
                        return inner;
                    }
                    return Expr::Empty;
                }
            }
            min_size_placeholder(info.min_size)
        }
        Expr::LookAround(_, _) => Expr::Empty,
        Expr::AtomicGroup(_) => {
            if info.children.is_empty() {
                Expr::Empty
            } else {
                build_seek_pattern_impl(
                    &info.children[0],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts,
                    state,
                )
            }
        }
        Expr::GeneralNewline { unicode } => {
            if *unicode {
                Expr::Delegate {
                    inner: String::from(r"(?:\r\n|[\n\x0B\x0C\r\x85\u{2028}\u{2029}])"),
                    casei: false,
                }
            } else {
                Expr::Delegate {
                    inner: String::from(r"(?:\r\n|[\n\x0B\x0C\r])"),
                    casei: false,
                }
            }
        }
        Expr::Conditional { .. } => {
            // Include the condition so consuming conditions stay over-approximated; zero-width
            // conditions become empty and the union degenerates to truth|false.
            let cond = if !info.children.is_empty() {
                build_seek_pattern_impl(
                    &info.children[0],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts.not_at_pattern_end(),
                    state,
                )
            } else {
                Expr::Empty
            };
            let truth = if info.children.len() >= 2 {
                build_seek_pattern_impl(
                    &info.children[1],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts,
                    state,
                )
            } else {
                Expr::Empty
            };
            let false_branch = if info.children.len() >= 3 {
                build_seek_pattern_impl(
                    &info.children[2],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts,
                    state,
                )
            } else {
                Expr::Empty
            };
            let cond_true = if is_empty(&cond) {
                truth
            } else if is_empty(&truth) {
                cond
            } else {
                seq(vec![cond, truth])
            };
            alt(vec![cond_true, false_branch])
        }
        Expr::Absent(Absent::Repeater(_)) => Expr::Delegate {
            inner: String::from("(?s:.*?)"),
            casei: false,
        },
        Expr::Absent(Absent::Expression { .. }) => {
            if info.children.len() >= 2 {
                build_seek_pattern_impl(
                    &info.children[1],
                    group_info_map,
                    depth,
                    inlined_groups,
                    opts,
                    state,
                )
            } else {
                Expr::Empty
            }
        }
        Expr::KeepOut
        | Expr::ContinueFromPreviousMatchEnd
        | Expr::BacktrackingControlVerb(_)
        | Expr::BackrefExistsCondition { .. }
        | Expr::Absent(_) => Expr::Empty,
        // Approximate: avoid ascii/unicode-specific handling while staying permissive.
        Expr::LiteralBytes { bytes } => Expr::Delegate {
            inner: alloc::format!("(?s:.{{0,{}}}?)", bytes.len()),
            casei: false,
        },
        Expr::Literal { .. } | Expr::Any { .. } | Expr::Delegate { .. } => clone_expr(info.expr),
        Expr::AstNode(..) => {
            unreachable!("unexpected expr variant after analysis")
        }
    }
}

// ---------- normalization / combination ----------

/// Normalize and combine a seek-pattern [`Expr`]:
/// flatten concats/alts, drop empties, and merge adjacent compatible repeats/delegates/literals.
pub(crate) fn normalize_seek_expr(expr: Expr) -> Expr {
    match expr {
        Expr::Concat(children) => {
            let mut flat = Vec::with_capacity(children.len());
            for c in children {
                flatten_concat(normalize_seek_expr(c), &mut flat);
            }
            merge_seq_runs(&mut flat);
            seq(flat)
        }
        Expr::Alt(children) => {
            let mut flat = Vec::with_capacity(children.len());
            for c in children {
                flatten_alt(normalize_seek_expr(c), &mut flat);
            }
            alt(flat)
        }
        Expr::Repeat {
            child,
            lo,
            hi,
            greedy,
        } => {
            let child = normalize_seek_expr(*child);
            if is_empty(&child) {
                Expr::Empty
            } else {
                repeat(child, lo, hi, greedy)
            }
        }
        other => other,
    }
}

fn flatten_concat(expr: Expr, out: &mut Vec<Expr>) {
    match expr {
        Expr::Empty => {}
        Expr::Concat(children) => {
            for c in children {
                flatten_concat(c, out);
            }
        }
        other => out.push(other),
    }
}

fn flatten_alt(expr: Expr, out: &mut Vec<Expr>) {
    match expr {
        Expr::Alt(children) => {
            for c in children {
                flatten_alt(c, out);
            }
        }
        other => out.push(other),
    }
}

fn seq(mut parts: Vec<Expr>) -> Expr {
    parts.retain(|p| !is_empty(p));
    match parts.len() {
        0 => Expr::Empty,
        1 => parts.pop().unwrap(),
        _ => Expr::Concat(parts),
    }
}

fn alt(mut parts: Vec<Expr>) -> Expr {
    match parts.len() {
        0 => Expr::Empty,
        1 => parts.pop().unwrap(),
        _ => Expr::Alt(parts),
    }
}

fn repeat(child: Expr, lo: usize, hi: usize, greedy: bool) -> Expr {
    // Seek only needs plausible start positions, but preserve greediness for faithful string forms.
    Expr::Repeat {
        child: Box::new(child),
        lo,
        hi,
        greedy,
    }
}

fn is_empty(e: &Expr) -> bool {
    matches!(e, Expr::Empty)
}

/// Make `inner`, the body of a group, match everything that a case-insensitive backref to the
/// group can match.
fn wrap_casei(mut inner: Expr) -> Expr {
    if is_empty(&inner) {
        return Expr::Empty;
    }
    widen_classes_for_casei(&mut inner);
    // If it's a simple literal, mark casei; otherwise use a non-capturing-style group via
    // serializing through a delegate wrapper of (?i:...).
    match inner {
        Expr::Literal { val, .. } => Expr::Literal { val, casei: true },
        other => {
            let mut s = String::new();
            other.to_str(&mut s, 0);
            Expr::Delegate {
                inner: alloc::format!("(?i:{})", s),
                casei: false,
            }
        }
    }
}

/// Replace the classes that `(?i:...)` makes narrower with any character. `[^a]` can capture `A`,
/// which a case-insensitive backref then matches as `a` or `A`, but `(?i:[^a])` excludes both.
fn widen_classes_for_casei(expr: &mut Expr) {
    if let Expr::Delegate {
        inner,
        casei: false,
    } = expr
    {
        if !casei_flag_folds_class(inner) {
            *expr = Expr::Any {
                newline: true,
                crlf: false,
            };
        }
        return;
    }
    for child in expr.children_iter_mut() {
        widen_classes_for_casei(child);
    }
}

/// Whether `(?i:class)` matches the characters of `class` in every case. Also `true` if `class` is
/// not a character class, and `false` if that can't be determined.
fn casei_flag_folds_class(class: &str) -> bool {
    let mut ctx = HirCtx::new(true, false);
    let folded = match parse_fragment(class, &mut ctx).map(Hir::into_kind) {
        Some(HirKind::Class(Class::Unicode(mut folded))) => {
            if folded.try_case_fold_simple().is_err() {
                return false;
            }
            folded
        }
        Some(HirKind::Class(Class::Bytes(_))) | None => return false,
        Some(_) => return true,
    };
    let flagged = parse_fragment(&alloc::format!("(?i:{})", class), &mut ctx);
    matches!(
        flagged.as_ref().map(Hir::kind),
        Some(HirKind::Class(Class::Unicode(flagged))) if *flagged == folded
    )
}

fn clone_expr(e: &Expr) -> Expr {
    // Expr:Clone
    e.clone()
}

/// Merge adjacent sequence elements with identical atoms and compatible repeat bounds.
/// This lets inlined backref bodies combine with their source, e.g. `\w+`·`\w+` -> `\w{2,}`.
fn merge_seq_runs(parts: &mut Vec<Expr>) {
    crate::optimize::merge_adjacent_seek_repeat_runs(parts);
}

/// Returns `true` if `pattern` contains at least one character that provides useful filtering
/// (i.e. a literal character, character class, or anchor rather than just wildcards/quantifiers).
///
/// This is a conservative approximation: any pattern containing `[`, `\`, `^`, `$`, or an
/// alphanumeric character is considered useful. The primary goal is to reject fully
/// unconstrained patterns such as `.*`.
pub fn seek_pattern_is_useful(pattern: &str) -> bool {
    pattern
        .bytes()
        .any(|b| matches!(b, b'[' | b'\\' | b'^' | b'$' | b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9'))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::alloc::string::ToString;
    use crate::analyze::{analyze, AnalyzeContext};
    use crate::compile::populate_group_info_map;
    use crate::optimize::{optimize, OptimizeOptions};
    use crate::ExprTree;
    use crate::Regex;

    /// Build the seek pattern for a regex string and return it.
    fn get_seek_pattern(re: &str) -> String {
        let mut tree = Expr::parse_tree(re).unwrap();
        get_seek_pattern_for_tree(&mut tree)
    }

    /// Build the seek pattern for a regex string parsed with the given flags.
    fn get_seek_pattern_with_flags(re: &str, flags: u32) -> String {
        let mut tree = Expr::parse_tree_with_flags(re, flags).unwrap();
        get_seek_pattern_for_tree(&mut tree)
    }

    fn get_seek_pattern_for_tree(tree: &mut ExprTree) -> String {
        let requires_capture_group_fixup = optimize(tree, OptimizeOptions::default());

        let info = analyze(
            &tree,
            AnalyzeContext {
                explicit_capture_group_0: requires_capture_group_fixup,
                ..AnalyzeContext::default()
            },
        )
        .unwrap();

        let mut group_info_map = Map::new();
        populate_group_info_map(&mut group_info_map, &info);
        build_seek_pattern_string(&info, &group_info_map, false)
    }

    #[test]
    fn seek_pattern_conditionals_preserve_empty_alternatives() {
        for (pattern, haystack) in [
            (r"(a)?b(?(1)c)", "b"),
            (r"(a)?b(?(1)c|)", "b"),
            (r"(a)?b(?(1)|c)", "ab"),
        ] {
            let seek_pattern = get_seek_pattern(pattern);
            assert!(
                regex::Regex::new(&seek_pattern).unwrap().is_match(haystack),
                "{pattern:?} produced {seek_pattern:?}, excluding {haystack:?}"
            );
        }
    }

    #[test]
    fn seek_pattern_backref_no_anchor() {
        assert_eq!(get_seek_pattern(r"(abc)\1"), "abcabc");
        // case-insensitive literal inlined as casei literal; combined
        assert_eq!(
            get_seek_pattern(r"(?i)(abc)\1"),
            "(?i:a)(?i:b)(?i:c)(?i:(?i:a)(?i:b)(?i:c))"
        );
    }

    #[test]
    fn seek_pattern_backref_with_start_anchor() {
        // Backref to a group whose body starts with `^`: the anchor should be dropped from the
        // inlined backref position but kept at the group definition site.
        assert_eq!(get_seek_pattern(r"(^a)\1"), "^aa");
    }

    #[test]
    fn seek_pattern_backref_with_start_anchor_variable_length() {
        assert_eq!(get_seek_pattern(r"(^a+)\1"), "^a{2,}");
    }

    #[test]
    fn seek_pattern_backref_with_end_anchor() {
        // Backref to a group ending with `$`: the anchor is dropped in the inline position.
        assert_eq!(get_seek_pattern(r"(a$)\1"), "a$a");
    }

    #[test]
    fn seek_pattern_backref_only_anchor() {
        // Backref to a group that is only a positional anchor.
        // The group emits `^` (min_size=0); the backref drops `^` and emits nothing.
        assert_eq!(get_seek_pattern(r"(^)\1"), "^");
    }

    #[test]
    fn seek_pattern_backref_drops_word_boundaries() {
        // `(\bb)\1` matches `bb`, where there is no boundary before the second `b`.
        assert_eq!(get_seek_pattern(r"(\bb)\1"), r"\bbb");
        assert_eq!(get_seek_pattern(r"(a\B)\1"), r"a\Ba");
        // a subroutine call evaluates the boundary again
        assert_eq!(get_seek_pattern(r"(\bb)\g<1>"), r"\bb\bb");
    }

    #[test]
    fn seek_pattern_casei_backref_to_negated_class() {
        // `[^a]` can capture `A`, which `(?i:[^a])` excludes.
        assert_eq!(get_seek_pattern(r"([^a])(?i:\1)"), "[^a](?i:(?s:.))");
        assert_eq!(get_seek_pattern(r"(\P{Lu})(?i:\1)"), r"\P{lu}(?i:(?s:.))");
        // no letter in the class, or all cases of each letter
        assert_eq!(get_seek_pattern(r"([^,])(?i:\1)"), "[^,](?i:[^,])");
        assert_eq!(get_seek_pattern(r"(\w)(?i:\1)"), r"\w(?i:\w)");
        // `(?i:...)` adds the other case
        assert_eq!(get_seek_pattern(r"([ab])(?i:\1)"), "[ab](?i:[ab])");
    }

    #[test]
    fn seek_pattern_lookahead_dropped() {
        // Lookahead is zero-width and is dropped; only the literal outside the lookahead is kept.
        assert_eq!(get_seek_pattern(r"(?=foo)bar"), "bar");
    }

    #[test]
    fn seek_pattern_casei_literal_backref_with_anchor() {
        assert_eq!(get_seek_pattern(r"(?i:(^a))\1"), "^(?i:a)(?i:a)");
    }

    #[test]
    fn seek_pattern_easy_expr_preserved() {
        // Easy (non-hard) expressions without capture groups are serialised verbatim via to_str.
        assert_eq!(get_seek_pattern(r"abc"), "abc");
        assert_eq!(get_seek_pattern(r"a|b"), "a|b");
        assert_eq!(get_seek_pattern(r"a+b*c?"), "a+b*c?");
        assert_eq!(get_seek_pattern(r"\ba+b*c?\b"), r"\ba+b*c?\b");
        assert_eq!(
            get_seek_pattern(r"\b{start-half}foo\b{end-half}"),
            r"\b{start-half}foo\b{end-half}"
        );
    }

    #[test]
    fn seek_pattern_easy_expr_with_capture_group_strips_group_wrapper() {
        // Easy expressions with capture groups drop the capture group wrappings.
        assert_eq!(get_seek_pattern(r"(abc)"), "abc");
        assert_eq!(get_seek_pattern(r"(abc(def))(?<named>ghi)"), "abcdefghi");
    }

    #[test]
    fn seek_pattern_optimized_easy_expr_strips_group_wrapper() {
        // Optimized patterns lose the capture group wrappings
        assert_eq!(get_seek_pattern(r"(?=abc)"), "abc");
        assert_eq!(
            get_seek_pattern(r"(h)(e)(l)(l)(o)\s*(?=world)"),
            r"hello\s*world"
        );
    }

    #[test]
    fn seek_pattern_end_text_ignore_trailing_newlines_non_crlf() {
        // \Z (non-CRLF mode) — approximate with `\n*$` so the seek only visits positions
        // near end-of-text.
        assert_eq!(get_seek_pattern(r"abc\Z"), r"abc\n*$");
    }

    #[test]
    fn seek_pattern_end_text_ignore_trailing_newlines_crlf() {
        // \Z in CRLF mode — approximate with `(?:\r?\n)*$`.
        assert_eq!(get_seek_pattern(r"(?R)abc\Z"), r"abc[\r\n]*$");
    }

    #[test]
    fn seek_pattern_end_text_ignore_trailing_newlines_only() {
        // \Z alone (hard assertion) — just the seek pattern with no surrounding literal.
        assert_eq!(get_seek_pattern(r"\Z"), r"\n*$");
    }

    #[test]
    fn seek_pattern_backref_with_end_text_ignore_trailing_newlines() {
        // Backref to a group that ends with \Z: \Z is a positional anchor and should be
        // dropped when inlining the group body for the backref.
        assert_eq!(get_seek_pattern(r"(a\Z)\1"), r"aa\n*");
    }

    #[test]
    fn seek_pattern_end_text_ignore_trailing_newlines_not_at_end() {
        // \Z doesn't consume the trailing newlines, so it must not take them from what follows.
        assert_eq!(get_seek_pattern(r"abc\Z\n"), r"abc\n");
        assert_eq!(get_seek_pattern(r"(?R)abc\Z\n"), r"abc\n");
        assert_eq!(get_seek_pattern(r"(?:a\Z|b)\n"), r"(?:a|b)\n");
        assert_eq!(get_seek_pattern(r"(?:a\Z)?"), r"(?:a\n*$)??");
        assert_eq!(get_seek_pattern(r"(?:\n\Z){2}"), r"\n{2}?");
    }

    #[test]
    fn seek_pattern_subroutine_call_inlined() {
        assert_eq!(
            get_seek_pattern(r"([A-Z][a-z0-9]*)::\g<1>"),
            r"[A-Z][a-z0-9]*::[A-Z][a-z0-9]*"
        );
    }

    #[test]
    fn seek_pattern_subroutine_call_inlined_and_anchors_are_preserved() {
        assert_eq!(
            get_seek_pattern(r"((?m:^)[A-Z][a-z0-9]*)\n\g<1>"),
            "(?m:^)[A-Z][a-z0-9]*\\n(?m:^)[A-Z][a-z0-9]*"
        );
    }

    #[test]
    fn seek_pattern_self_referential_backref_is_bounded() {
        // Inlining a backref whose target transitively references the backref's
        // own ancestors would expand exponentially with recursion depth if we
        // didn't have cycle detection or a length cap to cause it to fall back
        // to a permissive placeholder instead of continuing to recurse.
        // Together these help to keep the seek pattern small (and, therefore, compilation
        // fast) rather than producing a multi-megabyte string which would likely not help
        // to narrow candidate start positions much better anyway.
        // Compiling it must succeed and stay well-formed.
        let mut tree = Expr::parse_tree(r"(end)(\s+(function))?(\s+((\3|\4|\5)))?").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        let info = analyze(
            &tree,
            AnalyzeContext {
                explicit_capture_group_0: requires_capture_group_fixup,
                ..AnalyzeContext::default()
            },
        )
        .unwrap();
        let mut group_info_map = Map::new();
        populate_group_info_map(&mut group_info_map, &info);
        let expr = build_seek_pattern(&info, &group_info_map, 0, false);
        let seek = seek_expr_to_string(&expr);
        // Bumps cap visited build steps at MAX_SEEK_PATTERN_NODES; unbumped
        // placeholders/wrappers and normalization can add a small fixed overhead.
        assert!(count_nodes(&expr) <= MAX_SEEK_PATTERN_NODES + MAX_SEEK_PATTERN_NODES / 64);
        assert!(!seek.is_empty());
        Regex::new(r"(end)(\s+(function))?(\s+((\3|\4|\5)))?").unwrap();
    }

    fn count_nodes(e: &Expr) -> usize {
        1 + e.children_iter().map(count_nodes).sum::<usize>()
    }

    #[test]
    fn seek_recursive_subroutine_with_empty_base_preserves_leftmost_match() {
        let pattern = r"(?<g>(?:a\g<g>)?)b";
        let haystack = "aab";

        let mut options_no_seek = crate::RegexOptionsBuilder::new();
        let expected = options_no_seek
            .seek(false)
            .build(pattern.to_string())
            .unwrap()
            .find(haystack)
            .unwrap();

        let mut options = crate::RegexOptionsBuilder::new();
        options.seek(true);
        let actual = options
            .build(pattern.to_string())
            .unwrap()
            .find(haystack)
            .unwrap();

        assert_eq!(
            expected.map(|m| (m.start(), m.end())),
            actual.map(|m| (m.start(), m.end()))
        );
        assert_eq!(expected.unwrap().start, 0);
    }

    #[test]
    fn seek_pattern_recursive_subroutine_is_inlined_once() {
        let pattern = r"(?<tuple>\((?:[^()]|\g<tuple>)+\))\s*(?!=[=>])(?==)";
        let seek = get_seek_pattern(pattern);
        assert_eq!(seek, r#"\((?:[^()]|\((?:[^()]|(?s:.)+?)+?\))+?\)\s*="#);
    }

    #[test]
    fn seek_pattern_literal_bytes() {
        // In Unicode mode \xFF parses to a `Literal` (handled by the easy to_str path).
        assert_eq!(get_seek_pattern(r"\xFF"), r"ÿ");
    }

    #[test]
    fn seek_pattern_literal_bytes_ascii_mode() {
        // In non-Unicode mode \xFF parses to `LiteralBytes`, which is hard and so
        // reaches the seek-pattern arm that interpolates the byte length.
        assert_eq!(get_seek_pattern_with_flags(r"\xFF", 0), r"(?s:.{0,1}?)");
        // Two separate byte escapes are a Concat of two LiteralBytes nodes.
        assert_eq!(
            get_seek_pattern_with_flags(r"\xFF\xFF", 0),
            r"(?s:.{0,1}?)(?s:.{0,1}?)"
        );
    }

    #[test]
    fn seek_pattern_backref_delegate_combines() {
        // \w+ inlined twice becomes \w{2,}
        assert_eq!(get_seek_pattern(r"(\w+)\1"), r"\w{2,}");
    }
}
