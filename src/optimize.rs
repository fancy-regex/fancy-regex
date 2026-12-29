// Copyright 2025 The Fancy Regex Authors.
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

//! Optimization of regex expressions.

use crate::parse::ExprTree;
use crate::Expr;
use crate::LookAround;

use alloc::boxed::Box;
use alloc::sync::Arc;
use alloc::vec;
use alloc::vec::Vec;
use bit_set::BitSet;
use core::mem;

/// Options controlling the optimization pass.
///
/// Using a struct (rather than a bare boolean parameter) makes the call site
/// self-documenting and leaves room for future options without breaking the
/// signature.
#[derive(Debug, Clone, Copy, Default)]
pub struct OptimizeOptions {
    /// When true, skip the KeepOut (`\K`) and trailing-lookahead rewrites that
    /// would otherwise make the pattern delegatable. See [`optimize`].
    pub find_not_empty: bool,
}

/// Rewrite the expression tree to help the VM compile an efficient program.
///
/// `find_not_empty` controls which rewrites are applied:
///
/// - **Always applied** (they preserve match semantics and capture semantics,
///   so they're safe under `find_not_empty`): nested-repeat simplification and
///   ambiguous-concat-repeat rewriting. These don't create delegation by
///   themselves, so they can't accidentally make a `find_not_empty` pattern
///   delegatable.
/// - **Skipped when `find_not_empty` is set**: KeepOut (`\K`) and trailing
///   positive-lookahead hoisting. Both rewrites wrap the prefix in an explicit
///   capture group 0, which is what flips `info.hard` to `false` and lets the
///   pattern delegate to regex-automata. But the delegated (`Wrap`) path has
///   no way to reject empty matches — the `OPTION_FIND_NOT_EMPTY` flag is only
///   honored on the `Fancy` path — so a `find_not_empty` pattern must stay on
///   the VM. Skipping these two rewrites is enough to keep it hard; the safe
///   rewrites above are still applied.
///
/// Returns a boolean to say whether the new tree explicitly contains capture group 0.
pub fn optimize(tree: &mut ExprTree, options: OptimizeOptions) -> bool {
    let find_not_empty = options.find_not_empty;
    // self recursion prevents us from moving the trailing lookahead out of group 0
    let requires_capture_group_fixup = if !tree.self_recursive && !find_not_empty {
        // KeepOut (\K) optimization is tried first; it also handles a trailing positive
        // lookahead when both are present, so we skip the standalone lookahead pass in
        // that case to avoid creating a second explicit capture group 0.
        if optimize_keepout(tree) {
            true
        } else {
            optimize_trailing_lookahead(tree)
        }
    } else {
        false
    };

    // These rewrites preserve match and capture semantics, so they're safe to
    // apply even when the pattern must stay on the VM (e.g. `find_not_empty`).
    // An explicit capture group 0 added above is numbered before the pattern's own groups.
    let mut next_group = if requires_capture_group_fixup { 0 } else { 1 };
    // A conditional like `(?(1)a|b)` observes group 1 just like a backreference does.
    let mut referenced_groups = tree.backrefs.clone();
    referenced_groups.union_with(&tree.condition_groups);
    optimize_nested_repeats(&mut tree.expr, &referenced_groups, &mut next_group);
    optimize_merge_adjacent_atoms(&mut tree.expr);
    optimize_ambiguous_concat_repeats(&mut tree.expr);

    requires_capture_group_fixup
}

/// Simplify nested repeat quantifiers (e.g. `(?:x+)+` → `x+`) to help
/// the VM avoid catastrophic backtracking from deeply nested quantifiers.
/// Repeats around capture groups get special consideration not to affect
/// capture semantics. This means that:
/// - if a backreference or a conditional refers to the group, the optimization is not valid
///   (`backrefs` holds the groups referred to by either).
/// - if the outer group is optional, the capture group can be skipped entirely,
///   so we need to preserve that behavior.
fn optimize_nested_repeats(expr: &mut Expr, backrefs: &BitSet, next_group: &mut usize) {
    // Capture groups are numbered in the order this walk enters them, so after visiting the
    // children, `first_group..*next_group` are the groups inside `expr`.
    let first_group = *next_group;
    if let Expr::Group(_) = expr {
        *next_group += 1;
    }
    for child in expr.children_iter_mut() {
        optimize_nested_repeats(child, backrefs, next_group);
    }
    let has_backrefs = !backrefs.is_empty();

    let replacement = if let Expr::Repeat {
        child,
        lo: outer_lo,
        hi: outer_hi,
        greedy: outer_greedy,
    } = expr
    {
        if let Expr::Repeat {
            child: inner_child,
            lo: inner_lo,
            hi: inner_hi,
            greedy: inner_greedy,
        } = child.as_ref()
        {
            // the outer repeat's child is itself a bare Repeat (no
            // capture group involved). Folding the two quantifiers together is
            // always safe.
            if let Some(result_kind) = can_simplify(
                *outer_lo,
                *outer_hi,
                *outer_greedy,
                *inner_lo,
                *inner_hi,
                *inner_greedy,
            ) {
                let result_kind =
                    downgrade_to_optional(result_kind, has_backrefs, inner_child.as_ref());
                Some(compose_repeat(
                    Box::new(inner_child.as_ref().clone()),
                    result_kind,
                ))
            } else {
                None
            }
        } else if let Expr::Group(group) = child.as_mut() {
            if let Expr::Repeat {
                child: inner_child,
                lo: inner_lo,
                hi: inner_hi,
                greedy: inner_greedy,
            } = group.as_ref()
            {
                if *outer_lo == 0 {
                    // outer_lo == 0 (ZeroOrMore or Optional). When there are no
                    // backreferences and the group's content is self-absorbing (an
                    // unbounded repeat like `x+`), downgrade the outer {0,} (ZeroOrMore)
                    // to ? (Optional). This is safe because (X+)* = (X+)? when X is
                    // self-absorbing, and without backreferences the differing group
                    // participation count is unobservable. The ? form is more efficient
                    // for the VM (single backtrack point instead of a loop).
                    if !has_backrefs && *outer_hi == usize::MAX && is_self_absorbing(group.as_ref())
                    {
                        *outer_hi = 1;
                    }
                    None
                } else if (first_group..*next_group).any(|group| backrefs.contains(group)) {
                    // A backreference can observe which iteration the group captured last:
                    // `(a+)+\1` on "aaaa" captures "a" (from 2..3), but `(a+)\1` captures "aa",
                    // and `^(?:(\d+)+,)\1$` would no longer match "12,2" at all.
                    None
                } else if *inner_lo == 0 && *inner_hi == 1 {
                    // `(x?)+` must not become `(x*)`: the group's capture is its last
                    // iteration, which can only be a single `x`, but `(x*)` would capture
                    // the whole run (`(b?)+` on "bb" captures "b", `(b*)` captures "bb").
                    None
                } else {
                    // Here we only optimize when outer_lo is > 0 (i.e. not Optional or ZeroOrMore)
                    // This is because, when the outer repeat is optional, the capture group can be
                    // skipped entirely, correctly yielding an unmatched (None) capture.
                    // If we were to use the simplified form, it would always enter the group,
                    // yielding Some(""). So we must not simplify in that case to preserve
                    // capture semantics.

                    if let Some(result_kind) = can_simplify(
                        *outer_lo,
                        *outer_hi,
                        *outer_greedy,
                        *inner_lo,
                        *inner_hi,
                        *inner_greedy,
                    ) {
                        let result_kind =
                            downgrade_to_optional(result_kind, has_backrefs, inner_child.as_ref());
                        Some(Expr::Group(Arc::new(compose_repeat(
                            Box::new(inner_child.as_ref().clone()),
                            result_kind,
                        ))))
                    } else {
                        None
                    }
                }
            } else {
                None
            }
        } else {
            None
        }
    } else {
        None
    };

    if let Some(replacement) = replacement {
        *expr = replacement;
    }
}

/// Merge adjacent identical backreferences or subroutine calls in concatenations,
/// e.g. `\1\1\1` -> `\1{3}` and `\g<1>\g<1>` -> `\g<1>{2}`. This preserves
/// semantics and reduces duplication in the compiled program.
fn optimize_merge_adjacent_atoms(expr: &mut Expr) {
    for child in expr.children_iter_mut() {
        optimize_merge_adjacent_atoms(child);
    }

    if let Expr::Concat(children) = expr {
        merge_adjacent_backref_subroutine_runs(children);
    }
}

/// Merge `b` into `prev` when both are the same mergeable atom/repeat with compatible greediness.
/// On success, `prev` is replaced with the merged repeat and `true` is returned.
pub(crate) fn try_merge_adjacent_repeat_pair(
    prev: &mut Expr,
    b: &Expr,
    eligible_atom: fn(&Expr) -> bool,
) -> bool {
    let Some((atom_a, lo_a, hi_a, greedy_a)) = repeat_parts_for_merge(prev, eligible_atom) else {
        return false;
    };
    let Some((atom_b, lo_b, hi_b, greedy_b)) = repeat_parts_for_merge(b, eligible_atom) else {
        return false;
    };
    if greedy_a != greedy_b || atom_a != atom_b {
        return false;
    }
    // A subroutine call can match in more than one way. `\g<1>?\g<1>` tries
    // every way of matching two calls before a single one, but `\g<1>{1,2}`
    // tries a single call before the first call backtracks. So only merge
    // into a fixed count, which keeps the order of `\g<1>\g<1>?`.
    if lo_a != hi_a && matches!(atom_a, Expr::SubroutineCall(_)) {
        return false;
    }
    let lo = lo_a.saturating_add(lo_b);
    let hi = match (hi_a, hi_b) {
        (usize::MAX, _) | (_, usize::MAX) => usize::MAX,
        (x, y) => x.saturating_add(y),
    };
    *prev = if lo == 1 && hi == 1 {
        atom_a.clone()
    } else {
        Expr::Repeat {
            child: Box::new(atom_a.clone()),
            lo,
            hi,
            greedy: greedy_a,
        }
    };
    true
}

/// Return (atom, lo, hi, greedy) for a mergeable atom or repeat thereof.
pub(crate) fn repeat_parts_for_merge(
    e: &Expr,
    eligible_atom: fn(&Expr) -> bool,
) -> Option<(&Expr, usize, usize, bool)> {
    match e {
        Expr::Repeat {
            child,
            lo,
            hi,
            greedy,
        } if eligible_atom(child.as_ref()) => Some((child.as_ref(), *lo, *hi, *greedy)),
        _ if eligible_atom(e) => Some((e, 1, 1, true)),
        _ => None,
    }
}

pub(crate) fn is_backref_or_subroutine_atom(e: &Expr) -> bool {
    matches!(e, Expr::Backref { .. } | Expr::SubroutineCall(_))
}

pub(crate) fn is_simple_seek_merge_atom(e: &Expr) -> bool {
    matches!(
        e,
        Expr::Delegate { .. } | Expr::Literal { .. } | Expr::Any { .. } | Expr::LiteralBytes { .. }
    )
}

pub(crate) fn merge_adjacent_backref_subroutine_runs(parts: &mut Vec<Expr>) {
    if parts.len() < 2 {
        return;
    }
    let mut out: Vec<Expr> = Vec::with_capacity(parts.len());
    for e in parts.drain(..) {
        if let Some(prev) = out.last_mut() {
            if try_merge_adjacent_repeat_pair(prev, &e, is_backref_or_subroutine_atom) {
                continue;
            }
        }
        out.push(e);
    }
    *parts = out;
}

pub(crate) fn merge_adjacent_seek_repeat_runs(parts: &mut Vec<Expr>) {
    // Only merge explicit repeats of simple atoms (e.g. \w+ as delegate) to avoid
    // mis-quantifying complex delegate patterns.
    if parts.len() < 2 {
        return;
    }
    let mut out: Vec<Expr> = Vec::with_capacity(parts.len());
    for e in parts.drain(..) {
        if let Some(prev) = out.last_mut() {
            if try_merge_adjacent_seek_repeat(prev, &e) {
                continue;
            }
        }
        out.push(e);
    }
    *parts = out;
}

fn try_merge_adjacent_seek_repeat(prev: &mut Expr, b: &Expr) -> bool {
    let (lo_a, hi_a, greedy_a) = match prev {
        Expr::Repeat {
            child,
            lo,
            hi,
            greedy,
        } if is_simple_seek_merge_atom(child) => (*lo, *hi, *greedy),
        _ => return false,
    };
    let (atom_b, lo_b, hi_b, greedy_b) = match b {
        Expr::Repeat {
            child,
            lo,
            hi,
            greedy,
        } if is_simple_seek_merge_atom(child) => (child.as_ref(), *lo, *hi, *greedy),
        _ => return false,
    };
    let same_atom = match prev {
        Expr::Repeat { child, .. } => child.as_ref() == atom_b,
        _ => false,
    };
    if !same_atom || greedy_a != greedy_b {
        return false;
    }
    let lo = lo_a.saturating_add(lo_b);
    let hi = match (hi_a, hi_b) {
        (usize::MAX, _) | (_, usize::MAX) => usize::MAX,
        (x, y) => x.saturating_add(y),
    };
    if let Expr::Repeat {
        lo: plo, hi: phi, ..
    } = prev
    {
        *plo = lo;
        *phi = hi;
    }
    true
}

fn optimize_ambiguous_concat_repeats(expr: &mut Expr) {
    for child in expr.children_iter_mut() {
        optimize_ambiguous_concat_repeats(child);
    }

    if let Expr::Concat(children) = expr {
        rewrite_concat_repeat_windows(children);
    }

    let should_rewrite = if let Expr::Repeat {
        child,
        lo,
        hi,
        greedy,
    } = &*expr
    {
        *greedy && *hi == usize::MAX && check_repeated_concat(child.as_ref(), *lo)
    } else {
        false
    };

    if should_rewrite {
        let owned = mem::replace(expr, Expr::Empty);
        if let Expr::Repeat { child, lo, .. } = owned {
            *expr = build_repeated_concat(*child, lo);
        }
    }
}

fn rewrite_concat_repeat_windows(children: &mut Vec<Expr>) {
    let mut ix = 0;
    while ix + 2 < children.len() {
        if check_concat_repeat_triplet(&children[ix], &children[ix + 1], &children[ix + 2]) {
            let mut left = Expr::Empty;
            let mut middle = Expr::Empty;
            let mut right = Expr::Empty;
            mem::swap(&mut left, &mut children[ix]);
            mem::swap(&mut middle, &mut children[ix + 1]);
            mem::swap(&mut right, &mut children[ix + 2]);
            // The replacement is itself a concat (or, for the bounded branch, an
            // alternation), so splice its children in directly to avoid nesting
            // a Concat inside a Concat (which the pretty-printer would wrap in
            // an extra `(?:...)` group).
            let replacement = build_concat_repeat_triplet(left, middle, right);
            let replacement_children: Vec<Expr> = match replacement {
                Expr::Concat(children) => children,
                other => vec![other],
            };
            let replacement_len = replacement_children.len();
            children.splice(ix..ix + 3, replacement_children);
            ix += replacement_len;
        } else {
            ix += 1;
        }
    }
}

fn check_concat_repeat_triplet(left: &Expr, middle: &Expr, right: &Expr) -> bool {
    let Expr::Repeat {
        child: left_inner,
        lo: left_lo,
        hi: left_hi,
        greedy: left_greedy,
    } = left
    else {
        return false;
    };
    let Expr::Repeat {
        child: right_inner,
        lo: right_lo,
        hi: right_hi,
        greedy: right_greedy,
    } = right
    else {
        return false;
    };
    let Expr::Repeat {
        child: middle_inner,
        lo: middle_lo,
        hi: middle_hi,
        greedy: true,
    } = middle
    else {
        return false;
    };

    // Factoring the repeats can skip or duplicate a capture. It also tries
    // the middle before skipping it, which changes the priority of a lazy
    // repeat or a compound middle such as the one in a*(?:aab)?a+.
    (is_unbounded_repeat(*left_lo, *left_hi, *left_greedy)
        || is_bounded_repeat(*left_lo, *left_hi, *left_greedy))
        && (is_unbounded_repeat(*right_lo, *right_hi, *right_greedy)
            || is_bounded_repeat(*right_lo, *right_hi, *right_greedy))
        && *middle_lo == 0
        && *middle_hi != 0
        && is_simple_seek_merge_atom(left_inner)
        && is_simple_seek_merge_atom(middle_inner)
        && left_inner.as_ref() == right_inner.as_ref()
        // With a bounded suffix, taking the middle earlier in the left run
        // can shorten the match if only some edge characters match the middle.
        // A case-sensitive literal is the same at every split point.
        && (*right_hi == usize::MAX
            || matches!(left_inner.as_ref(), Expr::Literal { casei: false, .. } | Expr::LiteralBytes { .. }))
        // Branches 1 and 2 move one edge into an optional group with the
        // middle. That is only sound when both edges are unbounded, so the
        // preserved edge can absorb the moved edge's contribution; bounded
        // edges would drop the case where both edges match without the middle
        // (e.g. `.?a?.?` matching "bc"). Branch 4 (bounded, both mandatory)
        // is safe because neither edge is nullable, so both-mandatory is
        // always allowed.
        && ((*left_hi == usize::MAX && *right_hi == usize::MAX)
            || (*left_lo >= 1 && *right_lo >= 1))
}

fn build_concat_repeat_triplet(left: Expr, middle: Expr, right: Expr) -> Expr {
    let Expr::Repeat {
        child: left_inner,
        lo: left_lo,
        hi: left_hi,
        ..
    } = left
    else {
        unreachable!("check_concat_repeat_triplet guarantees left is a Repeat");
    };
    let Expr::Repeat {
        child: middle_inner,
        hi: middle_hi,
        greedy: middle_greedy,
        ..
    } = middle
    else {
        unreachable!("check_concat_repeat_triplet guarantees middle is a Repeat");
    };
    let Expr::Repeat {
        child: right_inner,
        lo: right_lo,
        hi: right_hi,
        ..
    } = right
    else {
        unreachable!("check_concat_repeat_triplet guarantees right is a Repeat");
    };

    let mandatory_middle = Expr::Repeat {
        child: middle_inner,
        lo: 1,
        hi: middle_hi,
        greedy: middle_greedy,
    };

    let left_repeat = |lo: usize, hi: usize| Expr::Repeat {
        child: left_inner.clone(),
        lo,
        hi,
        greedy: true,
    };
    let right_repeat = |lo: usize, hi: usize| Expr::Repeat {
        child: right_inner.clone(),
        lo,
        hi,
        greedy: true,
    };

    if left_lo == 0 && right_lo != 0 {
        // The left repeat has no required minimum but the right one does, so
        // moving the left repeat (with the middle) into an optional prefix is
        // safe: when the prefix is skipped the mandatory right repeat still
        // supplies its own minimum, and any a's the left would have taken can
        // be absorbed by the right repeat (same atom).
        // E.g. `\w*\.?\w+` → `(?:\w*\.{1})?\w+`, `a{0,}b?a{2,}` → `(?:a*b{1})?a{2,}`.
        let head = Expr::Concat(vec![left_repeat(left_lo, usize::MAX), mandatory_middle]);
        let optional_head = Expr::Repeat {
            child: Box::new(head),
            lo: 0,
            hi: 1,
            greedy: true,
        };
        Expr::Concat(vec![optional_head, right_repeat(right_lo, usize::MAX)])
    } else if right_lo == 0 {
        // The left repeat is the stricter (higher or equal lo) side and the right
        // repeat has no required minimum, so moving it into the optional suffix is
        // safe.
        let prefix = left_repeat(left_lo, usize::MAX);
        let tail = Expr::Concat(vec![mandatory_middle, right_repeat(right_lo, usize::MAX)]);
        let optional_tail = Expr::Repeat {
            child: Box::new(tail),
            lo: 0,
            hi: 1,
            greedy: true,
        };
        Expr::Concat(vec![prefix, optional_tail])
    } else if left_hi == usize::MAX && right_hi == usize::MAX {
        // Both edge repeats require at least one match and are unbounded
        // (e.g. a+b?a+, a{2,}b?a{2,}). Moving either into an optional group
        // would drop that minimum when the middle is absent, so keep the left
        // repeat mandatory and make the tail choose between the middle+right
        // path and consuming the right repeat's minimum directly. This
        // preserves the combined minimum (L+R) while bounding the no-middle
        // backtracking to a single A{R} choice.
        let prefix = left_repeat(left_lo, usize::MAX);
        let middle_and_right =
            Expr::Concat(vec![mandatory_middle, right_repeat(right_lo, usize::MAX)]);
        let right_min = right_repeat(right_lo, right_lo);
        let tail = Expr::Alt(vec![middle_and_right, right_min]);
        Expr::Concat(vec![prefix, tail])
    } else {
        // Both edge repeats require at least one match and at least one side is
        // bounded above (e.g. a{2,5}b?a{1,4}). Keeping the edges separate still
        // backtracks over their boundary, so instead merge the whole run into a
        // single repeat with the combined bounds [L+R, L_hi+R_hi] and emit
        // `( A{L,*} M{1,h} A{R,*} | A{L+R, L_hi+R_hi} )`. The first alternative
        // still consumes the middle, the second absorbs the combined run
        // directly. This is only safe when neither edge contains a capture
        // group, because merging changes the number of iterations each group
        // participates in.
        let left_part = Expr::Concat(vec![
            left_repeat(left_lo, left_hi),
            mandatory_middle,
            right_repeat(right_lo, right_hi),
        ]);
        let merged = Expr::Repeat {
            child: left_inner.clone(),
            lo: left_lo + right_lo,
            hi: left_hi.saturating_add(right_hi),
            greedy: true,
        };
        Expr::Alt(vec![left_part, merged])
    }
}

fn check_repeated_concat(child: &Expr, outer_lo: usize) -> bool {
    if outer_lo != 0 && outer_lo != 1 {
        return false;
    }
    let Expr::Concat(children) = child else {
        return false;
    };
    let [prefix, optional_tail] = children.as_slice() else {
        return false;
    };
    let Expr::Repeat {
        child: tail_inner,
        lo: tail_lo,
        hi: tail_hi,
        greedy: tail_greedy,
    } = optional_tail
    else {
        return false;
    };
    if !*tail_greedy || *tail_lo != 0 || *tail_hi != 1 {
        return false;
    }
    let Expr::Concat(tail_children) = tail_inner.as_ref() else {
        return false;
    };
    let [_middle_part, right] = tail_children.as_slice() else {
        return false;
    };
    let Expr::Repeat {
        child: prefix_inner,
        lo: prefix_lo,
        hi: prefix_hi,
        greedy: prefix_greedy,
    } = prefix
    else {
        return false;
    };
    let Expr::Repeat {
        child: right_inner,
        lo: right_lo,
        hi: right_hi,
        greedy: right_greedy,
    } = right
    else {
        return false;
    };

    // Each iteration of `(?:A{p,}(?:M A{r,})?)+` starts with `A{p,}`, but only the
    // first one keeps it in `A{p,}(?:M A{r,})*`. Dropping the others is only sound
    // when p == 0: `(?:a+(?:ba+)?)+` must not match all of "ababa". A simple atom
    // keeps captures out of the edges. Which of the two edges matched decides which
    // group is set, and a backreference or a conditional can observe that.
    *prefix_lo == 0
        && is_unbounded_repeat(*prefix_lo, *prefix_hi, *prefix_greedy)
        && is_unbounded_repeat(*right_lo, *right_hi, *right_greedy)
        && is_simple_seek_merge_atom(prefix_inner)
        && prefix_inner.as_ref() == right_inner.as_ref()
}

fn build_repeated_concat(child: Expr, outer_lo: usize) -> Expr {
    let Expr::Concat(mut children) = child else {
        unreachable!("check_repeated_concat guarantees child is a Concat");
    };
    // children = [prefix_repeat, optional_tail]
    let optional_tail = children.pop().unwrap();
    let prefix = children.pop().unwrap();

    let Expr::Repeat {
        child: tail_inner, ..
    } = optional_tail
    else {
        unreachable!("check_repeated_concat guarantees tail is a Repeat");
    };
    let Expr::Concat(mut tail_children) = *tail_inner else {
        unreachable!("check_repeated_concat guarantees tail inner is a Concat");
    };
    // tail_children = [middle_part, right_repeat]
    let right = tail_children.pop().unwrap();
    let middle_part = tail_children.pop().unwrap();

    let repeated_tail = Expr::Repeat {
        child: Box::new(Expr::Concat(vec![middle_part, right])),
        lo: 0,
        hi: usize::MAX,
        greedy: true,
    };
    let core = Expr::Concat(vec![prefix, repeated_tail]);
    match outer_lo {
        1 => core,
        0 => Expr::Repeat {
            child: Box::new(core),
            lo: 0,
            hi: 1,
            greedy: true,
        },
        _ => unreachable!("check_repeated_concat guarantees outer_lo is 0 or 1"),
    }
}

/// Whether `expr` is a greedy, unbounded `X{lo,}` repeat. `lo` may be any
/// value, so the optimization also applies to patterns like `a{2,}`.
fn is_unbounded_repeat(_lo: usize, hi: usize, greedy: bool) -> bool {
    greedy && hi == usize::MAX
}

/// Whether `expr` is a greedy repeat with a finite upper bound (e.g. `a{2,5}`).
/// Used by the bounded branch, which only applies to edges that cap the number
/// of iterations.
fn is_bounded_repeat(lo: usize, hi: usize, greedy: bool) -> bool {
    greedy && hi != usize::MAX && hi >= lo
}

fn compose_repeat(child: Box<Expr>, result_kind: QuantifierKind) -> Expr {
    let (lo, hi) = result_kind.bounds();
    Expr::Repeat {
        child,
        lo,
        hi,
        greedy: true,
    }
}

/// Checks whether `(expr)*` is equivalent to `(expr)?`, i.e. whether the language
/// of `expr` is closed under concatenation (L(expr)·L(expr) ⊆ L(expr)).
///
/// This is true for greedy unbounded repeats (`X+` and `X*`) and `Empty`, but not
/// for bounded repeats like `X?` (where two iterations can match `X{2}` which a single
/// iteration cannot) or for simple atoms like a `Literal`. Lazy repeats are excluded
/// too: a single `X+?` iteration stops as early as it can, so `(X+?)*` matches more
/// than `(X+?)?`.
fn is_self_absorbing(expr: &Expr) -> bool {
    match expr {
        Expr::Repeat { hi, greedy, .. } => *greedy && *hi == usize::MAX,
        Expr::Group(inner) => is_self_absorbing(inner.as_ref()),
        Expr::Empty => true,
        _ => false,
    }
}

/// When the pattern has no backreferences, a `ZeroOrMore` result can be downgraded
/// to `Optional` if the inner child is self-absorbing (its language is closed under
/// concatenation). This produces a more efficient VM program because `?` creates a
/// single backtrack point instead of a loop, and the match result is unchanged.
fn downgrade_to_optional(
    result_kind: QuantifierKind,
    has_backrefs: bool,
    inner_child: &Expr,
) -> QuantifierKind {
    if !has_backrefs && result_kind == QuantifierKind::ZeroOrMore && is_self_absorbing(inner_child)
    {
        QuantifierKind::Optional
    } else {
        result_kind
    }
}

fn can_simplify(
    outer_lo: usize,
    outer_hi: usize,
    outer_greedy: bool,
    inner_lo: usize,
    inner_hi: usize,
    inner_greedy: bool,
) -> Option<QuantifierKind> {
    if !outer_greedy || !inner_greedy {
        return None;
    }

    let outer = quantifier_kind(outer_lo, outer_hi)?;
    let inner = quantifier_kind(inner_lo, inner_hi)?;

    match (inner, outer) {
        (QuantifierKind::OneOrMore, QuantifierKind::OneOrMore) => Some(QuantifierKind::OneOrMore),
        (QuantifierKind::ZeroOrMore, QuantifierKind::OneOrMore) => Some(QuantifierKind::ZeroOrMore),
        (QuantifierKind::Optional, QuantifierKind::OneOrMore) => Some(QuantifierKind::ZeroOrMore),
        (QuantifierKind::OneOrMore, QuantifierKind::ZeroOrMore) => Some(QuantifierKind::ZeroOrMore),
        (QuantifierKind::ZeroOrMore, QuantifierKind::ZeroOrMore) => {
            Some(QuantifierKind::ZeroOrMore)
        }
        (QuantifierKind::Optional, QuantifierKind::ZeroOrMore) => Some(QuantifierKind::ZeroOrMore),
        (QuantifierKind::OneOrMore, QuantifierKind::Optional) => Some(QuantifierKind::ZeroOrMore),
        (QuantifierKind::ZeroOrMore, QuantifierKind::Optional) => Some(QuantifierKind::ZeroOrMore),
        (QuantifierKind::Optional, QuantifierKind::Optional) => Some(QuantifierKind::Optional),
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum QuantifierKind {
    Optional,
    ZeroOrMore,
    OneOrMore,
}

impl QuantifierKind {
    fn bounds(self) -> (usize, usize) {
        match self {
            QuantifierKind::Optional => (0, 1),
            QuantifierKind::ZeroOrMore => (0, usize::MAX),
            QuantifierKind::OneOrMore => (1, usize::MAX),
        }
    }
}

fn quantifier_kind(lo: usize, hi: usize) -> Option<QuantifierKind> {
    match (lo, hi) {
        (0, 1) => Some(QuantifierKind::Optional),
        (0, usize::MAX) => Some(QuantifierKind::ZeroOrMore),
        (1, usize::MAX) => Some(QuantifierKind::OneOrMore),
        _ => None,
    }
}

fn optimize_keepout(tree: &mut ExprTree) -> bool {
    // Rewrites a root-level `\K` (KeepOut) in a Concat into an explicit capture group 0.
    //
    // `\K` resets the reported match start to the current position, so whatever follows it
    // is the "real" match.  By wrapping the suffix in a capture group we can delegate the
    // whole expression to regex-automata and read the result from group 1.
    //
    // Example: `\w+:\s*"\K[^"]*`  →  `\w+:\s*"([^"]*)`
    //
    // When a trailing positive lookahead is also present the two optimizations are merged
    // into a single new capture group to avoid needing two explicit group-0 wrappers:
    //
    // Example: `\w+:\s*"\K[^"]*(?=")`  →  `\w+:\s*"([^"]*)"`
    //
    // The optimization requires that none of the prefix children (before the \K) contain
    // capture groups.  If they do, the new wrapper group would not be group 1, which
    // breaks the `explicit_capture_group_0` mechanism that reads the match span from group 1.
    //
    // It also requires that none of them can run another `\K`. That would set the start of
    // group 0, so the VM would take the wrapper group for one that is already open, and would not
    // set its start again. Such a pattern is hard with or without this rewrite.

    let Expr::Concat(ref mut children) = tree.expr else {
        return false;
    };

    // Find the first KeepOut at the root concat level.
    let Some(keepout_pos) = children.iter().position(|e| matches!(e, Expr::KeepOut)) else {
        return false;
    };

    // Safety check: any capture group in the prefix would be numbered before our new
    // wrapper group, so it would become group 1 instead of our wrapper.
    let prefix_has_capture_groups = children[..keepout_pos]
        .iter()
        .any(|child| child.has_descendant_or_self(|e| matches!(e, Expr::Group(_))));
    if prefix_has_capture_groups {
        return false;
    }

    // A subroutine call counts as well, because the group it calls can contain a `\K`.
    let prefix_can_keep_out = children[..keepout_pos].iter().any(|child| {
        child.has_descendant_or_self(|e| matches!(e, Expr::KeepOut | Expr::SubroutineCall(_)))
    });
    if prefix_can_keep_out {
        return false;
    }

    // Drain KeepOut and everything after it.
    let mut tail: Vec<Expr> = children.drain(keepout_pos..).collect();
    // Remove the KeepOut itself (first element of `tail`).
    tail.remove(0);

    // Check whether the last remaining child is a trailing positive lookahead.
    // If so, pull its inner expression out so we can keep it outside the new group.
    let lookahead_inner = if let Some(Expr::LookAround(_, LookAround::LookAhead)) = tail.last() {
        let last = tail.pop().expect("just checked last is Some");
        if let Expr::LookAround(inner, LookAround::LookAhead) = last {
            Some(*inner)
        } else {
            unreachable!("already checked it is a lookahead");
        }
    } else {
        None
    };

    // Build the content of the new capture group from the remaining tail.
    let group_content = match tail.len() {
        0 => Expr::Empty,
        1 => tail.remove(0),
        _ => Expr::Concat(tail),
    };
    let group0 = Expr::Group(Arc::new(group_content));

    // Append: Group(suffix) and then the lookahead's inner expression (if any).
    children.push(group0);
    if let Some(la_inner) = lookahead_inner {
        children.push(la_inner);
    }

    tree.total_groups += 1;
    true
}

fn optimize_trailing_lookahead(tree: &mut ExprTree) -> bool {
    // returns a boolean to say whether the optimization was applied.
    // - if it was applied, capture group 0 is no longer implicit, but explicit
    //   if/when the whole expression gets delegated to regex-automata
    // converts i.e. original pattern `a(?=b)` when wrapped in the capture group 0
    // as `(a(?=b))`
    // to `(a)b`

    if let Expr::Concat(ref mut root_concat_children) = tree.expr {
        // we get the last child if it is a positive lookahead
        if let Some(Expr::LookAround(_, LookAround::LookAhead)) = root_concat_children.last() {
            // then pop the lookahead
            let lookahead_expr = root_concat_children
                .pop()
                .expect("lookaround should be popped");
            // take the rest of the children from the original Concat
            let group0_children = mem::take(root_concat_children);

            // extract the inner expression from the lookahead
            if let Expr::LookAround(inner, LookAround::LookAhead) = lookahead_expr {
                let group0 = Expr::Group(Arc::new(Expr::Concat(group0_children)));
                // compose new Concat: [Group0, lookahead inner expr]
                let new_concat = Expr::Concat(vec![group0, *inner]);
                tree.expr = new_concat;
                tree.total_groups += 1;
                return true;
            } else {
                unreachable!("already checked it is a lookahead");
            }
        }
    } else if let Expr::LookAround(ref mut inner, LookAround::LookAhead) = &mut tree.expr {
        let group0 = Expr::Group(Arc::new(Expr::Empty));
        let mut swap = Expr::Empty;
        mem::swap(&mut swap, inner);
        // compose new Concat: [Group0, lookahead inner expr]
        tree.expr = Expr::Concat(vec![group0, swap]);
        tree.total_groups += 1;
        return true;
    }
    false
}

#[cfg(test)]
mod tests {
    use super::vec;
    use super::Arc;
    use super::Box;
    use super::{optimize, OptimizeOptions};
    use crate::parse::make_literal;
    use crate::Expr;
    use alloc::string::String;

    fn optimized_pattern(pattern: &str) -> String {
        optimized_pattern_with_flags(pattern, crate::parse_flags::FLAG_UNICODE)
    }

    fn optimized_pattern_with_flags(pattern: &str, flags: u32) -> String {
        let mut tree = Expr::parse_tree_with_flags(pattern, flags).unwrap();
        optimize(&mut tree, OptimizeOptions::default());
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        s
    }

    fn oniguruma_flags() -> u32 {
        crate::parse_flags::FLAG_ONIGURUMA_MODE | crate::parse_flags::FLAG_UNICODE
    }

    #[test]
    fn trailing_positive_lookahead_optimized() {
        let mut tree = Expr::parse_tree("a(?=b)").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        assert_eq!(s, "(a)b");
    }

    #[test]
    fn standalone_positive_lookahead_optimized() {
        let mut tree = Expr::parse_tree("(?=b)").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        assert_eq!(s, "()b");
    }

    #[test]
    fn trailing_positive_lookahead_with_alternative_optimized() {
        let mut tree = Expr::parse_tree("a(?=b|c)").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        assert_eq!(s, "(a)(?:b|c)");
    }

    #[test]
    fn trailing_positive_lookahead_moved_even_if_not_easy() {
        let mut tree = Expr::parse_tree(r"(a)\1(?=c)").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        assert_eq!(
            tree.expr,
            Expr::Concat(vec![
                Expr::Group(Arc::new(Expr::Concat(vec![
                    Expr::Group(Arc::new(make_literal("a"))),
                    Expr::Backref {
                        group: 1,
                        casei: false
                    }
                ]))),
                make_literal("c"),
            ])
        );
    }

    #[test]
    fn trailing_positive_lookahead_left_alone_when_self_recursive() {
        let tree = Expr::parse_tree(r"ab?\g<0>?(?=a|$)").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn trailing_negative_lookahead_left_alone() {
        let tree = Expr::parse_tree(r"a(?!b)").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn trailing_positive_lookbehind_left_alone() {
        let tree = Expr::parse_tree(r"(?<=b)").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn non_trailing_positive_lookahead_left_alone() {
        let tree = Expr::parse_tree(r"a(?=(b))\1").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);

        let tree = Expr::parse_tree(r"(?=(b))\1").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn keepout_optimized() {
        let mut tree = Expr::parse_tree(r"ab\Kcd").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        assert_eq!(s, "ab(cd)");
    }

    #[test]
    fn keepout_at_start_of_concat_optimized() {
        let mut tree = Expr::parse_tree(r"\Kcd").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        assert_eq!(s, "(cd)");
    }

    #[test]
    fn keepout_with_trailing_lookahead_optimized_into_single_group() {
        // \K and trailing positive lookahead should be merged into one capture group,
        // not two separate group-0 wrappers.
        let mut tree = Expr::parse_tree(r#"ab\Kcd(?=e)"#).unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, true);
        let mut s = String::new();
        tree.expr.to_str(&mut s, 0);
        assert_eq!(s, "ab(cd)e");
    }

    #[test]
    fn keepout_left_alone_when_self_recursive() {
        let tree = Expr::parse_tree(r"ab?\g<0>?\Kc").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn keepout_inside_group_left_alone() {
        // \K inside a capturing group (not the root concat) should not be optimized
        let tree = Expr::parse_tree(r"c(a\Kb)d").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn keepout_with_prefix_capture_group_left_alone() {
        // When there's a capture group before \K, applying the optimization would make
        // that group become the first group (group 1) instead of our new wrapper, so
        // we must leave the pattern unchanged.
        let tree = Expr::parse_tree(r"(\w+)\K\s*(\w+)").unwrap();
        let mut optimized_tree = tree.clone();
        let requires_capture_group_fixup =
            optimize(&mut optimized_tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(&optimized_tree.expr, &tree.expr);
    }

    #[test]
    fn keepout_with_prefix_keepout_left_alone() {
        // The `\K` in the prefix sets the start of group 0 before our wrapper would.
        for pattern in [r"(?:a\K)?b\Kc", r"(?=a\K)\Kab", r"\g<x>b\K(?<x>\Ka)"] {
            let tree = Expr::parse_tree(pattern).unwrap();
            let mut optimized_tree = tree.clone();
            let requires_capture_group_fixup =
                optimize(&mut optimized_tree, OptimizeOptions::default());
            assert_eq!(requires_capture_group_fixup, false, "{pattern}");
            assert_eq!(&optimized_tree.expr, &tree.expr, "{pattern}");
        }
    }

    #[test]
    fn nested_plus_plus_simplified() {
        assert_eq!(optimized_pattern(r"(x+){1,}"), "(x+)");
    }

    #[test]
    fn nested_star_plus_simplified() {
        assert_eq!(optimized_pattern(r"(x*){1,}"), "(x*)");
    }

    #[test]
    fn nested_optional_plus_inside_group_not_simplified() {
        // The group captures its last iteration, which is at most one `x`.
        // Simplifying to (x*) would capture the whole run of `x`s.
        assert_eq!(optimized_pattern(r"(x?){1,}"), "(x?)+");
    }

    #[test]
    fn nested_optional_plus_without_group_simplified() {
        assert_eq!(optimized_pattern(r"(?:x?){1,}"), "x*");
    }

    #[test]
    fn nested_optional_optional_not_simplified() {
        // (x?)? — outer is Optional (lo=0), so the capture group can be
        // skipped entirely (→ None). Simplifying to (x?) would always enter
        // the group (→ Some("")), changing capture semantics.
        assert_eq!(optimized_pattern(r"(x?){0,1}"), "(x?)?");
    }

    #[test]
    fn nested_optional_star_not_simplified() {
        // Outer (x*){?} has lo=0, so the capture group can be
        // skipped (→ None). Simplifying would always enter the group.
        assert_eq!(optimized_pattern(r"(x*){0,1}"), "(x*)?");
    }

    #[test]
    fn nested_repeats_in_children_simplified() {
        // (x+){1,} is simplified (outer lo=1, group always participates).
        // (y*){0,} has outer lo=0, so the group can be skipped → None.
        // With no backreferences and a self-absorbing group content (y*),
        // the outer {0,} (*) is downgraded to ? since (y*)* = (y*)? = y*.
        assert_eq!(optimized_pattern(r"(x+){1,}(y*){0,}"), "(x+)(y*)?");
    }

    #[test]
    fn capture_group_preserved_when_nested_repeat_simplified() {
        assert_eq!(optimized_pattern(r"(x+){1,}"), "(x+)");
    }

    #[test]
    fn non_greedy_nested_repeats_left_alone() {
        assert_eq!(optimized_pattern(r"(x+?){1,}"), "(x+?)+");
        assert_eq!(optimized_pattern(r"(x+){0,1}?"), "(x+)??");
    }

    #[test]
    fn non_capturing_group_nested_repeats_still_simplified() {
        // Non-capturing groups are transparent (unwrapped by the parser), so
        // they hit the bare-Repeat branch which has no outer_lo guard.
        // These are safe because there is no capture group to preserve.
        assert_eq!(optimized_pattern(r"(?:x+){1,}"), "x+");
        assert_eq!(optimized_pattern(r"(?:x*){0,}"), "x*");
        assert_eq!(optimized_pattern(r"(?:x+)+"), "x+");
        assert_eq!(optimized_pattern(r"(?:x*)*"), "x*");
        assert_eq!(optimized_pattern(r"(?:x*)+"), "x*");
        assert_eq!(optimized_pattern(r"(?:x+)*"), "x*");
    }

    #[test]
    fn bounded_quantifier_left_alone() {
        let max = usize::MAX;
        assert_eq!(
            super::can_simplify(1, max, true, 1, max, true),
            Some(super::QuantifierKind::OneOrMore)
        );
        assert_eq!(super::can_simplify(2, max, true, 1, max, true), None);
    }

    #[test]
    fn nested_repeat_does_not_affect_capture_group_fixup_return() {
        let mut tree = Expr::parse_tree(r"(x+){1,}").unwrap();
        let requires_capture_group_fixup = optimize(&mut tree, OptimizeOptions::default());
        assert_eq!(requires_capture_group_fixup, false);
        assert_eq!(optimized_pattern(r"(x+){1,}"), "(x+)");
    }

    #[test]
    fn nested_repeats_from_oniguruma_adjacent_quantifiers_not_simplified() {
        // (x+){1,}{0,} — the outer {0,} has lo=0 so the capture group can be
        // skipped (→ None). Simplifying to (x*) would always enter the group.
        // With no backreferences, the trailing * is downgraded to ? since
        // (x+)* and (x+)? are equivalent (both match zero or more x) and
        // (x+)? is more efficient for the VM (single backtrack point).
        assert_eq!(
            optimized_pattern_with_flags(r"(x+){1,}{0,}", oniguruma_flags()),
            "(x+)?"
        );
    }

    #[test]
    fn backref_prevents_star_to_optional_downgrade() {
        // When there's a backreference, the * → ? downgrade must NOT happen
        // because the group participation count is observable via \1.
        let mut tree = Expr::parse_tree_with_flags(r"(x+){1,}{0,}\1", oniguruma_flags()).unwrap();
        optimize(&mut tree, OptimizeOptions::default());
        // \1 keeps the inner {1,} around the group, and folding it with the outer {0,}
        // gives ZeroOrMore (not downgraded to Optional) because has_backrefs is true.
        assert_eq!(
            tree.expr,
            Expr::Concat(vec![
                Expr::Repeat {
                    child: Box::new(Expr::Group(Arc::new(Expr::Repeat {
                        child: Box::new(make_literal("x")),
                        lo: 1,
                        hi: usize::MAX,
                        greedy: true,
                    }))),
                    lo: 0,
                    hi: usize::MAX,
                    greedy: true,
                },
                Expr::Backref {
                    group: 1,
                    casei: false,
                },
            ])
        );
    }

    #[test]
    fn backref_prevents_nested_repeat_simplification_around_group() {
        // \1 sees the group's last iteration, which (x+)+ and (x+) don't agree on.
        for pattern in [r"(x+){1,}\1", r"(x*){1,}\k<1>", r"((x)?){1,}\2"] {
            let tree = Expr::parse_tree(pattern).unwrap();
            let mut optimized_tree = Expr::parse_tree(pattern).unwrap();
            optimize(&mut optimized_tree, OptimizeOptions::default());
            assert_eq!(optimized_tree.expr, tree.expr, "{pattern}");
        }
    }

    #[test]
    fn conditional_prevents_nested_repeat_simplification_around_group() {
        // (?(1)...) sees whether group 1 matched in an earlier iteration.
        for pattern in [r"((?(1)a|b)+){1,}", r"((?(1)a|b)+){0,}"] {
            let tree = Expr::parse_tree(pattern).unwrap();
            let mut optimized_tree = Expr::parse_tree(pattern).unwrap();
            optimize(&mut optimized_tree, OptimizeOptions::default());
            assert_eq!(optimized_tree.expr, tree.expr, "{pattern}");
        }
    }

    #[test]
    fn backref_to_another_group_still_simplifies_nested_repeat() {
        let mut tree = Expr::parse_tree(r"(x+){1,}(y)\2").unwrap();
        optimize(&mut tree, OptimizeOptions::default());
        assert!(
            matches!(&tree.expr, Expr::Concat(children) if matches!(children[0], Expr::Group(_)))
        );
    }

    #[test]
    fn non_self_absorbing_group_not_downgraded() {
        // (x?){0,} — inner is Optional (lo=0, hi=1), not self-absorbing.
        // Even without backreferences, * is NOT downgraded to ? because
        // (x?)* = x* ≠ (x?)? = x? (they match different strings).
        assert_eq!(optimized_pattern(r"(x?){0,}"), "(x?)*");
    }

    #[test]
    fn lazy_repeat_not_downgraded() {
        // x+? stops after one x, so the outer * is what extends the match:
        // (x+?)* matches "xxx" but (x+?)? only matches "x".
        assert_eq!(optimized_pattern(r"(x+?){0,}"), "(x+?)*");
        assert_eq!(optimized_pattern(r"(?:(?:x+?)?){0,}"), "(?:x+?)*");
    }

    #[test]
    fn ambiguous_concat_repeats_simplified_basic() {
        assert_eq!(optimized_pattern(r"\s*\w?\s*"), r"\s*(?:\w{1}\s*)?");
    }

    #[test]
    fn ambiguous_concat_repeats_simplified_with_bounded_middle() {
        // left=\w* (lo=0) < right=\w+ (lo=1): right is mandatory suffix, left+middle become optional prefix
        assert_eq!(
            optimized_pattern(r"foo\w*\s{0,5}\w+"),
            r"foo(?:\w*\s{1,5})?\w+"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_leave_nongreedy_middle_alone() {
        assert_eq!(
            optimized_pattern(r"foo\w*\s{0,5}?\w+"),
            r"foo\w*\s{0,5}?\w+"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_simplified_with_plus_and_star() {
        // left=\s+ (lo=1) >= right=\s* (lo=0): left is mandatory prefix, right+middle become optional suffix
        assert_eq!(optimized_pattern(r"\s+\w{0,1}\s*"), r"\s+(?:\w{1}\s*)?");
        assert_eq!(optimized_pattern(r"^\s+\w{0,1}\s*$"), r"^\s+(?:\w{1}\s*)?$");
    }

    #[test]
    fn ambiguous_concat_repeats_inside_plus_simplified() {
        assert_eq!(optimized_pattern(r"(?:\s*\w?\s*)+"), r"\s*(?:\w{1}\s*)*");
    }

    #[test]
    fn ambiguous_concat_repeats_inside_star_simplified() {
        assert_eq!(
            optimized_pattern(r"(?:\s*\w?\s*)*"),
            r"(?:\s*(?:\w{1}\s*)*)?"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_inside_quantifier_need_a_nullable_left_edge() {
        // Every iteration needs its own `\w`, so the iterations can't be merged.
        assert_eq!(
            optimized_pattern(r"(?:\w+(?:-\w+)?)+"),
            r"(?:\w+(?:-\w+)?)+"
        );
        assert_eq!(
            optimized_pattern(r"(?:\w+\.?\w*)*"),
            r"(?:\w+(?:\.{1}\w*)?)*"
        );
        assert_eq!(
            optimized_pattern(r"(?:a{2,}(?:ba*)?)+"),
            r"(?:a{2,}(?:ba*)?)+"
        );
        // Only the left edge has to be nullable.
        assert_eq!(optimized_pattern(r"(?:a*(?:ba+)?)+"), r"a*(?:ba+)*");
    }

    #[test]
    fn ambiguous_concat_repeats_inside_quantifier_with_capture_left_alone() {
        assert_eq!(
            optimized_pattern(r"(?:(a)*(?:b(a)*)?)+"),
            r"(?:(a)*(?:b(a)*)?)+"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_star_optional_plus_uses_suffix() {
        // left=\w* (lo=0) < right=\w+ (lo=1): the more restrictive side becomes the mandatory
        // suffix to avoid making the rewritten expression more permissive than the original.
        // \w*\.?\w+ cannot match an empty string (requires at least one word char from \w+),
        // so the rewritten form must also require at least one word char.
        assert_eq!(optimized_pattern(r"\w*\.?\w+"), r"(?:\w*\.{1})?\w+");
    }

    #[test]
    fn ambiguous_concat_repeats_plus_optional_star_uses_prefix() {
        // left=\w+ (lo=1) >= right=\w* (lo=0): left is the mandatory prefix
        assert_eq!(optimized_pattern(r"\w+\.?\w*"), r"\w+(?:\.{1}\w*)?");
    }

    #[test]
    fn ambiguous_concat_repeats_min2_left_nullable() {
        // left edge has lo == 0, so it (with the middle) becomes an optional
        // prefix and the right edge stays mandatory as the suffix. Note that
        // `{0,}` is rendered as `*` by the pretty-printer.
        assert_eq!(optimized_pattern(r"a{0,}b?a{2,}"), r"(?:a*b{1})?a{2,}");
        // `\w{2,}` has lo == 2 (not 0), so with `\w{3,}` (lo == 3) this is the
        // both-mandatory case, not the left-nullable case.
        assert_eq!(
            optimized_pattern(r"\w{2,}\.?\w{3,}"),
            r"\w{2,}(?:\.{1}\w{3,}|\w{3})"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_min2_right_nullable() {
        // right edge has lo == 0, so it (with the middle) becomes an optional
        // suffix and the left edge stays mandatory as the prefix.
        assert_eq!(optimized_pattern(r"a{2,}b?a{0,}"), r"a{2,}(?:b{1}a*)?");
        // `\w{2,}` has lo == 2 (not 0), so with `\w{3,}` (lo == 3) this is the
        // both-mandatory case, not the right-nullable case.
        assert_eq!(
            optimized_pattern(r"\w{3,}\.?\w{2,}"),
            r"\w{3,}(?:\.{1}\w{2,}|\w{2})"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_min2_both_mandatory() {
        // both edges require at least one match: keep the left mandatory and
        // make the tail choose between the middle+right path and the right
        // repeat's minimum, preserving the combined minimum.
        assert_eq!(
            optimized_pattern(r"a{2,}b?a{2,}"),
            r"a{2,}(?:b{1}a{2,}|a{2})"
        );
        assert_eq!(
            optimized_pattern(r"^a{2,}b?a{2,}$"),
            r"^a{2,}(?:b{1}a{2,}|a{2})$"
        );
        assert_eq!(optimized_pattern(r"^a{2,}b?a+$"), r"^a{2,}(?:b{1}a+|a{1})$");
        assert_eq!(optimized_pattern(r"^a+b?a{2,}$"), r"^a+(?:b{1}a{2,}|a{2})$");
        // asymmetric minima: the stricter (left) edge stays mandatory and the
        // tail's no-middle path consumes the right edge's minimum.
        assert_eq!(
            optimized_pattern(r"a{3,}b?a{2,}"),
            r"a{3,}(?:b{1}a{2,}|a{2})"
        );
    }

    #[test]
    fn ambiguous_concat_repeats_bounded_both_mandatory() {
        // When at least one edge is bounded above, keeping the edges separate
        // still backtracks over their boundary, so the two runs are merged into
        // a single repeat with the combined bounds [L+R, L_hi+R_hi]: the first
        // alternative still consumes the middle, and the second absorbs the
        // combined run directly.
        assert_eq!(
            optimized_pattern(r"a{2,5}b?a{1,4}"),
            r"(?:a{2,5}b{1}a{1,4}|a{3,9})"
        );
        assert_eq!(
            optimized_pattern(r"^a{2,5}b?a{1,4}$"),
            r"^(?:a{2,5}b{1}a{1,4}|a{3,9})$"
        );
        // asymmetric bounds
        assert_eq!(
            optimized_pattern(r"a{2,3}b?a{1,4}"),
            r"(?:a{2,3}b{1}a{1,4}|a{3,7})"
        );
        assert_eq!(
            optimized_pattern(r"a{2,5}b?a{1,2}"),
            r"(?:a{2,5}b{1}a{1,2}|a{3,7})"
        );
        // one edge unbounded, the other bounded
        assert_eq!(optimized_pattern(r"a{2,5}b?a+"), r"(?:a{2,5}b{1}a+|a{3,})");
        assert_eq!(optimized_pattern(r"a+b?a{1,4}"), r"(?:a+b{1}a{1,4}|a{2,})");
    }

    #[test]
    fn ambiguous_concat_repeats_bounded_with_capture_left_alone() {
        // The bounded branch merges the two runs, which changes how many times
        // a capture group inside an edge participates, so it is left alone.
        assert_eq!(optimized_pattern(r"(a){2,5}b?a{1,4}"), r"(a){2,5}b?a{1,4}");
        assert_eq!(optimized_pattern(r"a{2,5}b?(a){1,4}"), r"a{2,5}b?(a){1,4}");
    }

    #[test]
    fn ambiguous_concat_repeats_both_nullable() {
        // both edges nullable (a{0,}b?a{0,} == a*b?a*): the left edge stays as
        // the mandatory prefix and the right edge (with the middle) becomes an
        // optional suffix. Both the original and the rewrite match the empty
        // string, so this is sound and still factors the ambiguous boundary.
        assert_eq!(optimized_pattern(r"a{0,}b?a{0,}"), r"a*(?:b{1}a*)?");
        assert_eq!(optimized_pattern(r"\s*\w?\s*"), r"\s*(?:\w{1}\s*)?");
    }

    #[test]
    fn ambiguous_concat_repeats_both_nullable_bounded_edges() {
        // bounded nullable edges must be left alone: moving one into an optional
        // group would drop the case where both edges match without the middle
        // (e.g. `.?a?.?` matching "bc"), so the guard rejects them.
        assert_eq!(optimized_pattern(r".?a?.?"), r".?a?.?");
        assert_eq!(optimized_pattern(r"^[^x]?a?[^x]?$"), r"^[^x]?a?[^x]?$");
    }

    #[test]
    fn ambiguous_concat_repeats_min2_inside_quantifier() {
        // A quantified whole group whose body has the min-2 triplet shape gets
        // its body rewritten; the outer quantifier is preserved as-is (the
        // repeated-concat collapse only applies when the rewritten tail is an
        // optional repeat, which the both-mandatory tail is not).
        assert_eq!(
            optimized_pattern(r"(?:a{2,}b?a{2,})+"),
            r"(?:a{2,}(?:b{1}a{2,}|a{2}))+"
        );
        assert_eq!(
            optimized_pattern(r"(?:a{2,}b?a{2,})*"),
            r"(?:a{2,}(?:b{1}a{2,}|a{2}))*"
        );
        assert_eq!(
            optimized_pattern(r"(?:a{2,}b?a{2,}){2,}"),
            r"(?:a{2,}(?:b{1}a{2,}|a{2})){2,}"
        );
    }

    #[test]
    fn merge_adjacent_backrefs() {
        let mut tree = Expr::parse_tree(r"(abc)\1\1\1").unwrap();
        let _ = optimize(&mut tree, OptimizeOptions::default());
        let Expr::Concat(children) = &tree.expr else {
            panic!("expected concat");
        };
        assert_eq!(children.len(), 2);
        assert!(matches!(children[0], Expr::Group(_)));
        assert!(matches!(
            children[1],
            Expr::Repeat { ref child, lo: 3, hi: 3, greedy: true }
                if matches!(**child, Expr::Backref { group: 1, casei: false })
        ));
    }

    #[test]
    fn merge_adjacent_subroutine_calls() {
        let mut tree = Expr::parse_tree(r"(abc)\g<1>\g<1>").unwrap();
        let _ = optimize(&mut tree, OptimizeOptions::default());
        let Expr::Concat(children) = &tree.expr else {
            panic!("expected concat");
        };
        assert_eq!(children.len(), 2);
        assert!(matches!(
            children[1],
            Expr::Repeat { ref child, lo: 2, hi: 2, greedy: true }
                if matches!(**child, Expr::SubroutineCall(1))
        ));
    }

    #[test]
    fn merge_adjacent_backrefs_mixed_with_repeat() {
        let mut tree = Expr::parse_tree(r"(a)\1{2}\1").unwrap();
        let _ = optimize(&mut tree, OptimizeOptions::default());
        let Expr::Concat(children) = &tree.expr else {
            panic!("expected concat");
        };
        assert_eq!(children.len(), 2);
        assert!(matches!(
            children[1],
            Expr::Repeat { ref child, lo: 3, hi: 3, greedy: true }
                if matches!(**child, Expr::Backref { group: 1, casei: false })
        ));
    }

    #[test]
    fn do_not_merge_different_backrefs() {
        let mut tree = Expr::parse_tree(r"(a)(b)\1\2").unwrap();
        let _ = optimize(&mut tree, OptimizeOptions::default());
        let Expr::Concat(children) = &tree.expr else {
            panic!("expected concat");
        };
        assert_eq!(children.len(), 4);
        assert!(matches!(children[2], Expr::Backref { group: 1, .. }));
        assert!(matches!(children[3], Expr::Backref { group: 2, .. }));
    }

    #[test]
    fn do_not_merge_subroutine_call_into_variable_repeat() {
        let mut tree = Expr::parse_tree(r"(a|ab)\g<1>?\g<1>").unwrap();
        let _ = optimize(&mut tree, OptimizeOptions::default());
        let Expr::Concat(children) = &tree.expr else {
            panic!("expected concat");
        };
        assert_eq!(children.len(), 3);
        assert!(matches!(
            children[1],
            Expr::Repeat { ref child, lo: 0, hi: 1, greedy: true }
                if matches!(**child, Expr::SubroutineCall(1))
        ));
        assert!(matches!(children[2], Expr::SubroutineCall(1)));
    }

    // Differential test using the std `regex` crate as a cross-check.
    //
    // Compares the original pattern against its optimized form on a set of
    // haystacks. Fails if either engine disagrees with the other.
    //
    // Because `Regex::new` always runs the optimization pass, comparing
    // `Regex::new(pat)` against `Regex::new(&optimized_pattern(pat))` would
    // just be testing the same compiled regex twice. To make the test
    // meaningful, we also compile the original pattern with optimization
    // disabled (via `RegexOptionsBuilder::optimize(false)`), so the
    // un-optimized tree is exercised against the optimized one. This is the
    // actual differential check: it verifies that the optimization pass
    // preserves match semantics.
    //
    // The std `regex` crate is used as an independent control where it can
    // parse the pattern.
    mod differential {
        use super::optimized_pattern;
        use crate::alloc::string::ToString;
        use crate::Regex;
        use crate::RegexOptionsBuilder;
        use regex::Regex as StdRegex;

        fn check(pat: &str, hay: &str) {
            let opt_str = optimized_pattern(pat);
            // optimized fancy-regex (default)
            let f_opt = Regex::new(pat).unwrap();
            // un-optimized fancy-regex (the real differential comparison)
            let f_no_opt = RegexOptionsBuilder::new()
                .optimize(false)
                .build(pat.to_string())
                .unwrap();
            let mo = f_opt.is_match(hay).unwrap();
            let mo2 = f_no_opt.is_match(hay).unwrap();
            assert_eq!(
                mo, mo2,
                "fancy optimized!=unoptimized pat={:?} opt={:?} hay={:?} opt={} no_opt={}",
                pat, opt_str, hay, mo, mo2
            );
            if let Ok(s_orig) = StdRegex::new(pat) {
                let ms = s_orig.is_match(hay);
                assert_eq!(
                    mo, ms,
                    "fancy!=std pat={:?} hay={:?} fancy={} std={}",
                    pat, hay, mo, ms
                );
            }
        }

        #[test]
        fn min2_edge_repeats() {
            let hays = [
                "", "a", "aa", "aaa", "aaaa", "aaaaa", "aaaaaa", "b", "ab", "ba", "aba", "aabaa",
                "baa", "abba", "bab", "abb", "aabb", "abab", "baba", "aab", "aaab", "baaa", "abbb",
                "aabbaa", "baaab", "ababa", "babab", "aaabaa", "baaaab",
            ];
            let pats = [
                r"^a{2,}b?a+$",
                r"^a+b?a{2,}$",
                r"^a{2,}b?a{2,}$",
                r"a{2,}b?a{2,}",
                r"a{2,}b?a+",
                r"a+b?a{2,}",
                r"\w{2,}\.?\w{2,}",
                r"\w{2,}\.?\w{3,}",
                r"\w{3,}\.?\w{2,}",
                r"ab{2,}c?ab{2,}",
                r"ab{2,}c?ab{3,}",
                r"ab{3,}c?ab{2,}",
                r"foo{2,}bar?foo{3,}",
                r"(?:a{2,}b?a{2,})+",
                r"(?:a{2,}b?a{2,})*",
                r"(?:a{2,}b?a{2,}){2,}",
                r"(?:a{2,}b?a{2,}){0,}",
                r"(?:a{2,}b?a{2,}){0,1}",
                r"(?:a{2,}b?a{2,}){1,}",
                r"(?:a{2,}b?a{2,}){1,1}",
                r"(?:a+b?a*)+",
                r"(?:a+b?a*)*",
                r"(?:a{2,}b?a*)+",
                r"(?:a{2,}b?a*)*",
                r"^a{3,}b?a{2,}$",
                r"^a{2,}b?a{3,}$",
                r"^a{2,}b?a{2,}$",
                r"a{3,}b?a{3,}",
                r"a{4,}b?a{2,}",
                r"a{2,}b?a{4,}",
                r"(?:a{3,}b?a{3,})+",
                r"(?:a{4,}b?a{2,})*",
                r"(?:a{2,}b?a{4,}){2,}",
                r"\w{2,}\.?\w{4,}",
                r"\w{4,}\.?\w{2,}",
                r"xy{3,}z?xy{3,}",
                r"xy{3,}z?xy{4,}",
                r"a{3,}b?a{2,}",
                r"^a{3,}b?a{2,}$",
                r"a{2,}b?a{3,}",
                r"a{4,}b?a{3,}",
                r"a{2,5}b?a{1,4}",
                r"^a{2,5}b?a{1,4}$",
                r"a{2,3}b?a{1,4}",
                r"a{2,5}b?a{1,2}",
                r"a{3,6}b?a{2,7}",
                r"ab{2,5}c?ab{1,4}",
                r"xy{3,6}z?xy{2,5}",
                r"a{2,5}b?a+",
                r"a+b?a{1,4}",
                r"a{2,3}b?a{1,4}",
                r"a{2,5}b?a{1,2}",
                r"a{3,6}b?a{2,7}",
                r"\w{2,5}\.?\w{1,4}",
                r"\w{1,4}\.?\w{2,5}",
            ];
            for p in pats {
                for h in hays.iter() {
                    check(p, h);
                }
            }
        }
    }
}
