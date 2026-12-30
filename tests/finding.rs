mod common;

use fancy_regex::{BytesMode, Error, Match, ParseError, RegexBuilder, RegexInput};
use matches::assert_matches;
use std::ops::Range;

#[test]
fn match_api() {
    let m = find_match(r"(\w+)", "... test").unwrap();
    assert_eq!(m.range(), (4..8));
    assert_eq!(Range::from(m), (4..8));
    assert_eq!(m.as_str(), "test");
}

#[test]
fn find_wrap() {
    assert_eq!(find(r"(\w+)", "... test"), Some((4, 8)));
    assert_eq!(find(r"(?m)^yes$", "foo\nyes\n"), Some((4, 7)));
}

#[test]
fn find_fancy_case_insensitive() {
    assert_eq!(find(r"(x|xy)\1", "XX"), None);
    assert_eq!(find(r"(x|xy)\1", "xx"), Some((0, 2)));
    assert_eq!(find(r"((?i:x|xy))\1", "XX"), Some((0, 2)));
}

#[test]
fn concat_repeats_preserve_match_priority() {
    assert_eq!(find(r"a+b??a*", "ab"), Some((0, 1)));
    assert_eq!(find(r"a*(?:aab)?a+", "aaba"), Some((0, 2)));
}

#[test]
fn concat_repeats_keep_the_greedy_split_with_a_bounded_suffix() {
    // Trying the branch with a mandatory middle first can backtrack the
    // left repeat too far for the bounded right repeat to catch up.
    assert_eq!(find(r"[ab]{1,3}b?[ab]{1,2}", "abaaa"), Some((0, 5)));
    assert_eq!(find(r"[ab]+b?[ab]{1,2}", "abaaa"), Some((0, 5)));
    assert_eq!(find(r"(?i:a){1,3}A?(?i:a){1,2}", "aAaaa"), Some((0, 5)));
}

#[test]
fn repeated_concat_keeps_the_minimum_of_each_iteration() {
    assert_eq!(find(r"^(?:\w+(?:-\w+)?)+$", "a-b"), Some((0, 3)));
    assert_eq!(find(r"^(?:\w+(?:-\w+)?)+$", "a-b-c"), None);
    assert_eq!(find(r"^(?:\w+\.?\w*)+$", "a..b"), None);
    assert_eq!(find(r"(?:a+(?:ba+)?)+", "ababa"), Some((0, 3)));
    assert_eq!(find(r"(?:a+b?a*)*", "abb"), Some((0, 2)));
    // on the VM
    assert_eq!(find(r"^(?:a+(?:ba+)?)+(?!c)", "ababa"), Some((0, 3)));
    // without a minimum on the left, the iterations can be merged
    assert_eq!(find(r"^(?:a*(?:ba+)?)+$", "ababa"), Some((0, 5)));
}

#[test]
fn repeated_concat_keeps_a_capture_that_a_conditional_checks() {
    // The second iteration has to match its `a` with group 1.
    assert_eq!(find(r"^(?:(a)*(?:(?(1)c|b)(a)*)?)+$", "bac"), Some((0, 3)));
}

#[test]
fn star_around_lazy_repeat() {
    assert_eq!(find(r"(a+?)*", "aaaa"), Some((0, 4)));
    assert_eq!(find(r"(?:(?:a+?)?)*", "aaaa"), Some((0, 4)));
    assert_eq!(find(r"(\w+?)*", "abc def"), Some((0, 3)));
}

#[test]
fn lookahead_grouping_single_expression() {
    // These would fail if the delegate expression was `^x|a` (if we didn't
    // group as `^(?:x|a)`).
    assert_eq!(find(r"(?=x|a)", "a"), Some((0, 0)));
    assert_eq!(find(r"(?=x|a)", "bbba"), Some((3, 3)));
}

#[test]
fn lookahead_grouping_multiple_expressions() {
    // These would fail if the delegate expression was `^ab|Bc` (if we didn't
    // preserve grouping of `(?:b|B)`).
    assert_eq!(find(r"(?=(?!x)a(?:b|B)c)", "aBc"), Some((0, 0)));
    assert_eq!(find(r"(?=(?!x)a(?:b|B)c)", "Bc"), None);
}

#[test]
fn lookbehind_grouping_single_expression() {
    assert_eq!(find(r"(?<=x|a)", "a"), Some((1, 1)));
    assert_eq!(find(r"(?<=x|a)", "ba"), Some((2, 2)));
    assert_eq!(find(r"(?<=^a)", "a"), Some((1, 1)));
    assert_eq!(find(r"(?<=^a)", "ba"), None);
}

#[test]
fn lookbehind_variable_sized_alt() {
    // These get compiled into multiple alternative lookbehinds
    assert_eq!(find(r"(?<=a|bc)", "xxa"), Some((3, 3)));
    assert_eq!(find(r"(?<=a|bc)", "xxbc"), Some((4, 4)));
    assert_eq!(find(r"(?<=a|bc)", "xx"), None);
    assert_eq!(find(r"(?<=a|bc)", "xxb"), None);
    assert_eq!(find(r"(?<=a|bc)", "xxc"), None);
}

#[test]
fn negative_lookbehind_variable_sized_alt() {
    assert_eq!(find(r"(?<!a|bc)x", "axx"), Some((2, 3)));
    assert_eq!(find(r"(?<!a|bc)x", "bcxx"), Some((3, 4)));
    assert_eq!(find(r"(?<!a|bc)x", "x"), Some((0, 1)));
    assert_eq!(find(r"(?<!a|bc)x", "bx"), Some((1, 2)));
    assert_eq!(find(r"(?<!a|bc)x", "cx"), Some((1, 2)));
    assert_eq!(find(r"(?<!a|bc)x", "ax"), None);
    assert_eq!(find(r"(?<!a|bc)x", "bcx"), None);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn lookbehind_alt_delegate_respects_unicode_and_bytes_mode() {
    // Four or more literal branches route the whole alternation through the
    // reverse DFA, which must honour the same syntax settings as every other
    // delegated engine rather than regex-automata's defaults.
    let pattern = r"(?<=\w|aa|bb|cc)x";
    let ascii = RegexBuilder::new(pattern)
        .bytes_mode(BytesMode::Ascii)
        .build()
        .unwrap();
    // ASCII \w cannot match the two bytes of 'é', so the lookbehind fails.
    assert_eq!(
        ascii.find("\u{e9}x").unwrap().map(|m| (m.start(), m.end())),
        None
    );
    assert_eq!(
        ascii.find("ax").unwrap().map(|m| (m.start(), m.end())),
        Some((1, 2))
    );

    let unicode = RegexBuilder::new(pattern).build().unwrap();
    assert_eq!(
        unicode
            .find("\u{e9}x")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((2, 3))
    );

    // A caller's delegate size limit must still be enforced on the reverse NFA.
    assert!(RegexBuilder::new(r"(?<=\d\d|aa|bb|[a-z]{200})x")
        .delegate_size_limit(500)
        .build()
        .is_err());
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn lookbehind_positive_variable_sized_functionality_easy() {
    assert_eq!(find(r"(?<=a(?:b|cd))x", "abx"), Some((2, 3)));
    assert_eq!(find(r"(?<=a(?:b|cd))x", "acdx"), Some((3, 4)));
    assert_eq!(find(r"(?<=a(?:b|cd))x", "ax"), None);
    assert_eq!(find(r"(?<=a(?:b|cd))x", "bcx"), None);

    assert_eq!(find(r"(?<=a+b+)x", "abx"), Some((2, 3)));
    assert_eq!(find(r"(?<=a+b+)x", "aabbx"), Some((4, 5)));
    assert_eq!(find(r"(?<=a+b+)x", "aaabbbx"), Some((6, 7)));
    assert_eq!(find(r"(?<=a+b+)x", "ax"), None);
    assert_eq!(find(r"(?<=a+b+)x", "bx"), None);
    assert_eq!(find(r"(?<=a+b+)x", "abcx"), None);
    assert_eq!(find(r"(?<=a+b+)c", "bc aabbc"), Some((7, 8)));

    assert_eq!(find(r"\b(?<=\|\s{0,9})(?:[gG]pu)\b", "|gpu"), Some((1, 4)));
    assert_eq!(
        find(r"\b(?<=\|\s{0,9})(?:[gG]pu)\b", "|  gpu"),
        Some((3, 6))
    );
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn lookbehind_negative_variable_sized_functionality_easy() {
    assert_eq!(find(r"(?<!a(?:b|cd))x", "abx"), None);
    assert_eq!(find(r"(?<!a(?:b|cd))x", "acdx"), None);
    assert_eq!(find(r"(?<!a(?:b|cd))x", "ax"), Some((1, 2)));
    assert_eq!(find(r"(?<!a(?:b|cd))x", "bcx"), Some((2, 3)));

    assert_eq!(find(r"(?<!a+b+)x", "abx"), None);
    assert_eq!(find(r"(?<!a+b+)x", "aabbx"), None);
    assert_eq!(find(r"(?<!a+b+)x", "aaabbbx"), None);
    assert_eq!(find(r"(?<!a+b+)x", "ax"), Some((1, 2)));
    assert_eq!(find(r"(?<!a+b+)x", "bx"), Some((1, 2)));
    assert_eq!(find(r"(?<!a+b+)x", "abcx"), Some((3, 4)));
    assert_eq!(find(r"(?<!a+b+)c", "aabbc bc"), Some((7, 8)));

    assert_eq!(find(r"\b(?<!\|\s{0,9})(?:[gG]pu)\b", "|gpu"), None);
    assert_eq!(find(r"\b(?<!\|\s{0,9})(?:[gG]pu)\b", "|  gpu"), None);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn lookbehind_with_word_boundary_and_variable_length() {
    // Test (?<=\ba+)b - word boundary followed by variable-length a's
    assert_eq!(find(r"(?<=\ba+)b", "aaab"), Some((3, 4)));
    assert_eq!(find(r"(?<=\ba+)b", " aaab"), Some((4, 5)));
    assert_eq!(find(r"(?<=\ba+)b", "ab"), Some((1, 2)));
    assert_eq!(find(r"(?<=\ba+)b", "xaaab"), None); // No word boundary
    assert_eq!(find(r"(?<=\ba+)b", "b"), None); // No 'a's before 'b'

    // Test (?<=\Ba+)b - NOT word boundary followed by variable-length a's
    assert_eq!(find(r"(?<=\Ba+)b", "a_aab"), Some((4, 5)));

    // Test negative lookbehind with word boundary
    assert_eq!(find(r"(?<!\ba+)b", "xaaab"), Some((4, 5))); // 'a's not preceded by word boundary
    assert_eq!(find(r"(?<!\ba+)b", "aaab"), None); // Word boundary before 'a's
    assert_eq!(find(r"(?<!\ba+)b", " aaab"), None); // Word boundary after space
    assert_eq!(find(r"(?<!\ba+)b", "b"), Some((0, 1))); // lookbehind doesn't match

    assert_eq!(
        find(r"(?=fuly)(?<=\b(?:[A-Z][a-z]*|[a-z]+))fuly\b", "Carefuly"),
        Some((4, 8))
    );

    assert_eq!(find(r"(.)b+(?<=\1\1b+)x", "aabbx"), Some((1, 5)));
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn lookbehind_positive_variable_sized_functionality_unicode() {
    assert_eq!(find_str_only(r"(?<=\b\w+\b)", "ežeras"), Some((7, 7)));
    assert_eq!(
        find_str_only(r"(?<=\b\w+[ ]\d)", "ežeras 123"),
        Some((9, 9))
    );
}

#[test]
fn unicode_word_boundary_in_lookbehind() {
    assert_eq!(find_str_only(r"(?<=\b\w{6}\b)", "ežeras"), Some((7, 7)));
    assert_eq!(
        find_str_only(r"(?<=\b)\w{6}(?<=\b)", "ežeras"),
        Some((0, 7))
    );
    assert_eq!(find_str_only(r"(?<=\b\w{6}\b)", "ežeras"), Some((7, 7)));
    assert_eq!(
        find_str_only(r"(?<=\b(\w{6})\b)\s+\1\b", "ežeras ežeras"),
        Some((7, 15))
    );
    assert_eq!(
        find_str_only(r"(?<=\b(\w{6})\b)\s+\1\b", "ąčęėįš šįėęčą"),
        None
    );
}

#[test]
fn unicode_word_boundary_in_hard_pattern() {
    assert_eq!(
        find_str_only(r"\b(\w+)\b\s+\1\b", "ežeras ežeras"),
        Some((0, 15))
    );
    assert_eq!(find_str_only(r"\b(\w+)\b\s+\1\b", "ežeras ežeras123"), None);
    assert_eq!(find_str_only(r"\b(\w+)\b\s+\1\b", "ąčęėįš šįėęčą"), None);
}

#[test]
fn lookbehind_containing_const_size_backref() {
    assert_eq!(find(r"(..)(?<=\1\1)", "yyxxxx"), Some((4, 6)));
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind_tries_all_candidates() {
    // when the rightmost seek-pattern candidate fails to verify as a lookbehind match,
    // the engine must try the next candidate to the left while still anchored at the
    // original lookbehind position — not re-anchor at a shorter range.
    //
    // Pattern `(?<=(a+)\1)x` at position 4 of "aaaax":
    // - seek pattern `a+` matches ending at 4 at offsets 0,1,2,3
    // - body `(a+)\1` needs >= 2 a's, so only offsets 0 and 2 are matches
    //   so if the test passes, it means it successfully skipped over offset 3
    assert_eq!(find(r"(?<=(a+)\1)x", "aaaax"), Some((4, 5)));
    assert_eq!(find(r"(?<=(?!^)(a+)\1)x", "aaaax"), Some((4, 5)));
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind_with_casei_backref_to_negated_class() {
    // `[^a]` captures `A`, which the backref matches again
    assert_eq!(find(r"([^a]+)-(?<=(?i:\1)-)", "A-"), Some((0, 2)));
    assert_eq!(find(r"([^a]+)-(?i:\1)(?<=-(?i:\1))", "A-a"), Some((0, 3)));
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind_collects_candidates_on_each_entry() {
    // The candidates collected for one hard lookbehind must not be reused when
    // a lookbehind is entered again at another position, or when another one
    // is entered: a negative lookbehind that matched at 0 left its candidate
    // list behind for the attempt at 1, and two lookbehinds in a row kept
    // trying each other's candidates until the backtrack limit was hit.
    assert_eq!(find(r"(b*)(?<!\1)c", "abc"), None);
    assert_eq!(find(r"(a*)b(?<=\1b)(c*)d(?<=\2d)", "abcd"), Some((0, 4)));
    assert_eq!(find(r"(a*)b(?<=\1b)(c*)d(?<=\2d)", "aabccd"), Some((0, 6)));
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn hard_variable_lookbehind_finds_match_with_many_candidates() {
    // With many candidate start positions (a+ in a long string), the engine
    // must still find the correct rightmost match rather than stopping early
    // or returning a wrong result.
    let haystack = "a".repeat(100) + "x";
    assert_eq!(
        find(r"(?<=(?!^)(a+)\1)x", &haystack),
        Some((haystack.len() - 1, haystack.len()))
    );
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn hard_variable_lookbehind_short_circuit_hits_limit() {
    // With a very low backtrack limit, candidate collection is bounded
    // and the backtrack limit is still hit.
    let haystack = "a".repeat(100) + "x";
    let r = RegexBuilder::new(r"(?<=(?!^)(a+)\1)x")
        .backtrack_limit(20)
        .build()
        .unwrap();
    let result = r.find(&haystack);
    assert!(
        matches!(
            result,
            Err(fancy_regex::Error::RuntimeError(
                fancy_regex::RuntimeError::BacktrackLimitExceeded
            ))
        ),
        "expected BacktrackLimitExceeded, got {:?}",
        result
    );
}

#[test]
fn lookahead_looks_left() {
    assert_eq!(find(r"a(?=\b)", "ab"), None);
    assert_eq!(find(r"a(?=\b)", "a."), Some((0, 1)));
    assert_eq!(find(r"a(?=\b|_)", "a."), Some((0, 1)));
    assert_eq!(find(r"a(?=_|\b)", "a."), Some((0, 1)));
}

#[test]
fn negative_lookahead_fail() {
    // This was a tricky one. There's a negative lookahead that contains a
    // "hard" alternative (because of the lookahead). When the VM gets to the
    // point where the body of the negative lookahead matched, it needs to fail
    // the negative lookahead match. That means it needs to pop the stack until
    // before the negative lookahead, and then fail. But how many times it has
    // to pop is not fixed, it depends on the body/VM state.
    assert_eq!(find(r"(?!a(?=b)|x)", "ab"), Some((1, 1)));
    assert_eq!(find(r"(?!`(?:[^`]+(?=`)|x)`)", "`a`"), Some((1, 1)));
}

#[test]
fn backref_for_unmatched_group() {
    assert_eq!(find(r"(a)?\1", "bb"), None);
}

#[test]
fn backref_with_multibyte() {
    assert_eq!(
        find_str_only(r"(.+)\1+", "x\u{1F431}\u{1F436}\u{1F431}\u{1F436}"),
        Some((1, 17))
    );
}

#[test]
fn case_insensitive_backref_with_non_ascii() {
    assert_eq!(
        find_str_only(r"(?i)(?<word>\w+)\s+\k<word>", "Greek : δ Δ"),
        Some((8, 13))
    );
    assert_eq!(
        find_str_only(r"(?i)(?<word>\w+)\s+\k<word>", "foo 🎯 test bar BaR"),
        Some((14, 21))
    );
}

#[test]
fn repeat_non_greedy() {
    // (?=a) to make it fancy and use VM
    assert_eq!(find(r"(a(?=a)){2,}?", "aaa"), Some((0, 2)));
    assert_eq!(find(r"(a(?=a)){2}?a", "aaa"), Some((0, 3)));
}

#[test]
fn empty_repeat_non_greedy() {
    // (?=b) to make it fancy and use VM
    assert_eq!(find(r"(a(?=b)|)+?", "ab"), Some((0, 1)));
    // This tests the "prevent zero-length match on repeat" logic
    assert_eq!(find(r"(a(?=b)|)+?x", "ab"), None);
}

#[test]
fn any_match_unicode_scalar_value() {
    assert_eq!(find_str_only(r"(.)\1", "\u{1F60A}\u{1F60A}"), Some((0, 8)));
    assert_eq!(
        find_str_only(r"(?s)(.)\1", "\u{1F60A}\u{1F60A}"),
        Some((0, 8))
    );
}

#[test]
fn delegates_match_unicode_scalar_value() {
    assert_eq!(find_str_only(r".(?=a)", "\u{1F60A}a"), Some((0, 4)));
    assert_eq!(find_str_only(r".(?=\ba+)", "\u{1F60A}a"), Some((0, 4)));
}

#[test]
fn keepout_matches_in_correct_place() {
    assert_eq!(find(r"a\Kb", "aaab"), Some((3, 4)));
    assert_eq!(find(r".+\Kb", "aaab"), Some((3, 4)));
    assert_eq!(find(r"(?:aaa\K)b", "aaab"), Some((3, 4)));
}

#[test]
fn keepout_in_lookarounds_match_in_correct_place() {
    assert_eq!(find(r"(?<=a\Kb)c", "abc"), Some((1, 3)));
    assert_eq!(find(r"(?<!a\Kb)c", "axc"), Some((2, 3)));
    assert_eq!(find(r"a(?=b\Kc)", "abc"), Some((1, 1)));
    assert_eq!(find(r"a(?=b\Kc)..", "abc"), Some((2, 3)));
    assert_eq!(find(r"a(?!b\Kc)", "abx"), Some((0, 1)));
}

#[test]
fn last_keepout_sets_the_match_start() {
    for (pattern, haystack, expected) in [
        (r"(?:x|a\K)b\K(?!d)c", "abc", Some((2, 3))),
        (r"(?:a\K)?b\K(?!c)", "ab", Some((2, 2))),
        (r"(?:\Ka)*b\K(?!c)", "aab", Some((3, 3))),
        (r"(?=\K)a\K(?!c)", "a", Some((1, 1))),
        (r"(?=a\K)\Ka(?!c)", "a", Some((0, 1))),
        (r"(?:a\K)?b\K(?!d)(?=c)", "abc", Some((2, 2))),
        // the `\K` before the last one is in the group which is called
        (r"\g<x>b\K(?!d)(?<x>\Ka|c)", "abc", Some((2, 3))),
        // without a second `\K`
        (r"ab\K(?!d)c", "abc", Some((2, 3))),
    ] {
        let found = common::assert_optimize_same(pattern, haystack);
        assert_eq!(found, expected, "{pattern} on {haystack:?}");
    }
}

#[test]
fn find_no_matches_when_continuing_from_previous_match_end_and_no_match_at_start_of_text() {
    assert_eq!(find(r"\G(\d)\d", " 1122 33"), None);
}

#[test]
fn find_iter() {
    let text = "11 22 33";

    for (i, mat) in common::regex(r"(\d)\d").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 2)),
            1 => assert_eq!((mat.start(), mat.end()), (3, 5)),
            2 => assert_eq!((mat.start(), mat.end()), (6, 8)),
            i => panic!("Expected 3 captures, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_overlapping_lookahead() {
    let text = "abcdef";

    for (i, mat) in common::regex(r"[a-z]{2}(?=[a-z])")
        .find_iter(text)
        .enumerate()
    {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 2)),
            1 => assert_eq!((mat.start(), mat.end()), (2, 4)),
            i => panic!("Expected 2 captures, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_zero_length() {
    let text = "ab1c2";

    for (i, mat) in common::regex(r"\d*(?=[a-z])").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 0)),
            1 => assert_eq!((mat.start(), mat.end()), (1, 1)),
            2 => assert_eq!((mat.start(), mat.end()), (2, 3)),
            i => panic!("Expected 3 captures, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_zero_length_longer_codepoint() {
    let text = "é1é";

    for (i, mat) in common::regex(r"\d*(?=é)").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 0)),
            1 => assert_eq!((mat.start(), mat.end()), (2, 3)),
            i => panic!("Expected 2 captures, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end() {
    let text = "1122 33";

    for (i, mat) in common::regex(r"\G(\d)\d").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 2)),
            1 => assert_eq!((mat.start(), mat.end()), (2, 4)),
            i => panic!("Expected 2 results, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end_with_zero_width_match() {
    let text = "1122 33";

    for (i, mat) in common::regex(r"\G\d*").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 4)),
            i => panic!("Expected 1 result, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end_inside_alternation_continue_last() {
    // Test that \G in alternation doesn't cause overzealous early bailout
    // Pattern: abc|\G1
    // The alternation allows matching "abc" at any position,
    // while \G1 only matches "1" at the continuation position
    let text = "1hello1 abc1";

    for (i, mat) in common::regex(r"abc|\G1").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        // Expected matches:
        // 1. "1" at position 0 (via \G1 branch at start)
        // 2. "abc" at position 8 (via abc branch)
        // 3. "1" at position 11 (via \G1 branch continuing from previous match end)
        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 1)),
            1 => assert_eq!((mat.start(), mat.end()), (8, 11)),
            2 => assert_eq!((mat.start(), mat.end()), (11, 12)),
            i => panic!("Expected 3 results, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end_inside_alternation_continue_first() {
    // Test with \G branch first in alternation: \G\d+|abc
    // This ensures the optimization doesn't incorrectly bail out
    let text = "123abc456";

    for (i, mat) in common::regex(r"\G\d+|abc").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        // Expected matches:
        // 1. "123" at position 0 (via \G\d+ branch at start)
        // 2. "abc" at position 3 (via abc branch continuing from previous match end)
        // 3. "456" at position 6 (via \G\d+ branch continuing from previous match end)
        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 3)),
            1 => assert_eq!((mat.start(), mat.end()), (3, 6)),
            2 => assert_eq!((mat.start(), mat.end()), (6, 9)),
            i => panic!("Expected 3 results, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end_inside_conditional_lookahead() {
    let text = "1a23ba456a";

    for (i, mat) in common::regex(r"(?((?=\G))a|b)").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        // Expected matches:
        // 1. "b" at position 4 (because \G didn't match)
        // 2. "a" at position 5 (because \G matches)
        match i {
            0 => assert_eq!((mat.start(), mat.end()), (4, 5)),
            1 => assert_eq!((mat.start(), mat.end()), (5, 6)),
            i => panic!("Expected 2 results, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end_inside_conditional_lookbehind() {
    let text = "1a23bab456a";

    for (i, mat) in common::regex(r"(?((?!\G))a|b)").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        // Expected matches:
        // 1. "a" at position 1 (because \G didn't match)
        // 2. "a" at position 5 (because \G didn't match)
        // 3. "b" at position 6 (because \G did match)
        // 4. "a" at position 10 (because \G didn't match)
        match i {
            0 => assert_eq!((mat.start(), mat.end()), (1, 2)),
            1 => assert_eq!((mat.start(), mat.end()), (5, 6)),
            2 => assert_eq!((mat.start(), mat.end()), (6, 7)),
            3 => assert_eq!((mat.start(), mat.end()), (10, 11)),
            i => panic!("Expected 4 results, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_continue_from_previous_match_end_single_match() {
    // Test basic \G behavior with find_iter - should only match at start
    let text = "123 456 789";

    // Should only match at position 0
    for (i, mat) in common::regex(r"\G\d+").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (0, 3)),
            i => panic!("Expected 1 result, got {}", i + 1),
        }
    }
}

#[test]
fn find_iter_attributes() {
    let text = "ab1c2";
    let regex = common::regex(r"\d*(?=[a-z])");

    let matches = regex.find_iter(text);

    assert_eq!(matches.text(), text);
    assert_eq!(regex.as_str(), matches.regex().as_str());
}

#[test]
fn find_iter_empty_repeat_issue70() {
    fn assert_expected_matches(pattern: &str) {
        let text = "a\naaa\n";
        let regex = common::regex(pattern);

        let matches: Vec<_> = regex.find_iter(text).collect();
        assert_eq!(matches.len(), 4);

        for i in 0..matches.len() {
            let mat = &matches[i].as_ref().unwrap();
            match i {
                0 => assert_eq!((mat.start(), mat.end()), (0, 0)),
                1 => assert_eq!((mat.start(), mat.end()), (2, 2)),
                2 => assert_eq!((mat.start(), mat.end()), (3, 5)),
                3 => assert_eq!((mat.start(), mat.end()), (6, 6)),
                i => panic!("Expected 4 results, got {}", i + 1),
            }
        }
    }

    assert_expected_matches(r"(?m)(?:^|a)+");
    assert_expected_matches(r"(?m)(?:^|a)(?:^|a)*");
    assert_expected_matches(r"(?m)(?>)(?:^|a)+");
    assert_expected_matches(r"(?m)(?>)(?:^|a)(?:^|a)*");
}

#[test]
fn find_iter_empty_repeat_non_greedy_issue70() {
    fn assert_expected_matches(pattern: &str) {
        let text = "a\naaa\n";
        let regex = common::regex(pattern);

        let matches: Vec<_> = regex.find_iter(text).collect();
        assert_eq!(matches.len(), 5);

        for i in 0..matches.len() {
            let mat = &matches[i].as_ref().unwrap();
            match i {
                0 => assert_eq!((mat.start(), mat.end()), (0, 0)),
                1 => assert_eq!((mat.start(), mat.end()), (2, 2)),
                2 => assert_eq!((mat.start(), mat.end()), (3, 4)),
                3 => assert_eq!((mat.start(), mat.end()), (4, 5)),
                4 => assert_eq!((mat.start(), mat.end()), (6, 6)),
                i => panic!("Expected 4 results, got {}", i + 1),
            }
        }
    }

    assert_expected_matches(r"(?m)(?:^|a)+?");
    assert_expected_matches(r"(?m)(?:^|a)(?:^|a)*?");
    assert_expected_matches(r"(?m)(?>)(?:^|a)+?");
    assert_expected_matches(r"(?m)(?>)(?:^|a)(?:^|a)*?");
}

#[test]
fn find_iter_empty_repeat_anchored_non_greedy_issue70() {
    fn assert_expected_matches(pattern: &str) {
        let text = "a\naaa\n";
        let regex = common::regex(pattern);

        let matches: Vec<_> = regex.find_iter(text).collect();
        assert_eq!(matches.len(), 3);

        for i in 0..matches.len() {
            let mat = &matches[i].as_ref().unwrap();
            match i {
                0 => assert_eq!((mat.start(), mat.end()), (0, 1)),
                1 => assert_eq!((mat.start(), mat.end()), (2, 5)),
                2 => assert_eq!((mat.start(), mat.end()), (6, 6)),
                i => panic!("Expected 3 results, got {}", i + 1),
            }
        }
    }

    assert_expected_matches(r"(?m)(?:^|a)+?$");
    assert_expected_matches(r"(?m)(?:^|a)(?:^|a)*?$");
    assert_expected_matches(r"(?m)(?>)(?:^|a)+?$");
    assert_expected_matches(r"(?m)(?>)(?:^|a)(?:^|a)*?$");
}

#[test]
fn find_iter_collect_when_backtrack_limit_hit() {
    use fancy_regex::Error;
    use fancy_regex::RuntimeError;

    let r = RegexBuilder::new("(x+x+)+(?>y)")
        .backtrack_limit(1)
        .build()
        .unwrap();
    let result: Vec<_> = r.find_iter("xxxxxxxxxxy").collect();
    assert_eq!(result.len(), 1);
    assert!(result[0].is_err());
    match &result[0].as_ref().err() {
        Some(Error::RuntimeError(RuntimeError::BacktrackLimitExceeded)) => {}
        _ => panic!("Expected RuntimeError::BacktrackLimitExceeded"),
    }
}

#[test]
fn find_conditional() {
    assert_eq!(find(r"(?(ab)c|d)", "acd"), Some((2, 3)));
    assert_eq!(find(r"(a)?b(?(1)c|d)", "abc"), Some((0, 3)));
    assert_eq!(find(r"(a)?b(?(1)c|d)", "abd"), Some((1, 3)));
}

#[test]
fn find_backtracks_into_repeat_before_disjoint_element() {
    // None of these repeats can start with what follows them, but an
    // iteration can still match in more than one way, so it has to stay open
    // to backtracking: `ab?` has to give its `b` back.
    assert_eq!(find(r"(?:(?:ab?)?b(?=c))+", "abc"), Some((0, 2)));
    assert_eq!(find(r"(?:(a+b?)?b\1)+", "aaba"), Some((1, 4)));
    // Both alternatives match the same text, but only the second one leaves
    // group 1 unset for the conditional.
    assert_eq!(find(r"(?:(?:(a)|a)?b(?(1)c|d))+", "abd"), Some((0, 3)));
    assert_eq!(
        find(r"(b){0}(?:(?:a\g<1>|ab)?c(?(1)x|y))+", "abcy"),
        Some((0, 4))
    );
}

#[test]
fn find_backtracks_into_subroutine_call_before_another_call() {
    // `\g<1>?\g<1>` tries every way of matching two calls before it tries a
    // single call, so the first call backtracks to `ab` and the second
    // matches `a`. As `\g<1>{1,2}` it would try a single `a` first.
    assert_eq!(find(r"(a|ab){0}\g<1>?\g<1>b?", "aba"), Some((0, 3)));
    assert_eq!(find(r"(a|ab){0}\g<1>*\g<1>b?", "aba"), Some((0, 3)));
    assert_eq!(find(r"(a|ab){0}\g<1>\g<1>?b?", "aba"), Some((0, 2)));
}

#[test]
fn find_endtext_before_newlines() {
    assert_eq!(find(r"\Z", "hello\nworld\n\n\n"), Some((11, 11)));
}

#[test]
fn find_endtext_ignore_trailing_newlines_non_crlf() {
    // \Z without CRLF mode: only bare \n chars are skipped at the end.
    // "abc\n\n" — \Z matches at position 3 (before the trailing newlines)
    assert_eq!(find(r"\Z", "abc\n\n"), Some((3, 3)));
    // No trailing newlines: \Z matches at the very end
    assert_eq!(find(r"\Z", "abc"), Some((3, 3)));
    // \r\n at the end: in non-CRLF mode the \r is NOT treated as a newline for \Z,
    // so \Z matches just before the trailing \n, not before the \r\n pair.
    assert_eq!(find(r"\Z", "abc\r\n"), Some((4, 4)));
}

#[test]
fn find_endtext_ignore_trailing_newlines_crlf() {
    // (?R) enables CRLF mode; \Z should then treat \r as part of trailing newlines too.
    assert_eq!(
        RegexBuilder::new(r"\Z")
            .crlf(true)
            .build()
            .unwrap()
            .find("abc\r\n")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((3, 3))
    );
    assert_eq!(
        RegexBuilder::new(r"\Z")
            .crlf(true)
            .build()
            .unwrap()
            .find("abc\r\r")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((3, 3))
    );
    // bare \n still works in CRLF mode
    assert_eq!(
        RegexBuilder::new(r"\Z")
            .crlf(true)
            .build()
            .unwrap()
            .find("abc\n")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((3, 3))
    );
}

#[test]
fn find_endtext_ignore_trailing_newlines_crlf_seek() {
    // (?R) enables CRLF mode; \Z should then treat \r as part of trailing newlines too.
    assert_eq!(
        RegexBuilder::new(r"\Z")
            .crlf(true)
            .seek(true) // TODO: ideally we would test every pattern with seek on and off automatically to compare them. Otherwise if we change the default, we might miss test case combinations in our tests.
            .build()
            .unwrap()
            .find("abc\r\n")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((3, 3))
    );
    assert_eq!(
        RegexBuilder::new(r"\Z")
            .crlf(true)
            .seek(true)
            .build()
            .unwrap()
            .find("abc\r\r")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((3, 3))
    );
    // bare \n still works in CRLF mode
    assert_eq!(
        RegexBuilder::new(r"\Z")
            .crlf(true)
            .seek(true)
            .build()
            .unwrap()
            .find("abc\n")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((3, 3))
    );
}

#[test]
fn continue_from_previous_match_with_lookahead_before() {
    let text = "123abc";

    // Lookahead doesn't consume, so \G should still be at position 0
    assert_eq!(find(r"(?=\d)\G\d+", text), Some((0, 3)));

    // Lookahead fails, so whole match fails
    assert_eq!(find(r"(?=[a-z])\G\d+", text), None);

    // Negative lookahead passes (not a letter), \G continues
    assert_eq!(find(r"(?![a-z])\G\d+", text), Some((0, 3)));

    // Negative lookahead fails (is a digit), match fails
    assert_eq!(find(r"(?!\d)\G\d+", text), None);
}

#[test]
fn continue_from_previous_match_in_alternation() {
    // Pattern: \G in alternation - tests whether \G behaves correctly in branches
    let text = "123abc";

    // First branch with \G should match
    assert_eq!(find(r"\G\d+|xyz", text), Some((0, 3)));

    // Second branch should also work when first fails
    assert_eq!(find(r"\Gxyz|\d+", text), Some((0, 3)));
    assert_eq!(find(r"\D+|\G123", text), Some((0, 3)));
}

#[test]
fn continue_from_previous_match_fails_when_not_at_continue_position() {
    // \G should fail when we're not at the position where the last match ended
    let text = " 123";

    // Starting match at position 0, but there's a space, so \G at position 0 followed by \d
    // should not match because we'd need to skip the space
    assert_eq!(find(r"\G\d+", text), None);
}

#[test]
fn continue_from_previous_match_at_min_position_zero() {
    let text = "123abc";

    assert_eq!(find(r"^x?\b(\G\d+)", text), Some((0, 3)));
    assert_eq!(find(r"(?:^|\b)x?(\G\d+)", text), Some((0, 3)));
    assert_eq!(find(r"(?:\G\d+|xyz)|abc", text), Some((0, 3)));
    assert_eq!(find(r"(?=\d)(?=1)\G\d+", text), Some((0, 3)));
    // Atomic group doesn't affect \G position checking
    assert_eq!(find(r"(?>\G)\d+", "123abc"), Some((0, 3)));
}

#[test]
fn find_iter_continue_from_previous_match_end_with_keepout() {
    // \G..\K produces zero-length matches because \K resets the reported start to
    // after the two consumed characters. Iteration should continue matching across
    // the whole string, advancing two bytes at a time, not stop after the first match.
    let text = "aabbcc";

    for (i, mat) in common::regex(r"\G..\K").find_iter(text).enumerate() {
        let mat = mat.unwrap();

        match i {
            0 => assert_eq!((mat.start(), mat.end()), (2, 2)),
            1 => assert_eq!((mat.start(), mat.end()), (5, 5)),
            i => panic!("Expected 2 results, got {}", i + 1),
        }
    }
}

#[test]
fn find_not_empty_skips_zero_length_match() {
    // \d* on text that doesn't start with a digit: normal mode matches empty at position 0,
    // find_not_empty mode rejects the zero-length match.
    let pattern = r"\d*";
    let text = "hello";

    let normal = common::regex(pattern);
    assert_eq!(
        normal.find(text).unwrap().map(|m| (m.start(), m.end())),
        Some((0, 0)),
    );

    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(
        not_empty.find(text).unwrap().map(|m| (m.start(), m.end())),
        None,
    );
}

#[test]
fn find_not_empty_find_iter() {
    // With find_iter, find_not_empty should keep non-empty matches but stop
    // when a zero-length match is encountered (returning None stops the iterator).
    let pattern = r"\d*";
    let text = "1a2";

    // Normal mode: "1" at 0-1, empty at 1-1 skipped (adjacent to last match end),
    // "2" at 2-3, empty at 3-3 skipped (adjacent to last match end), done.
    let normal: Vec<(usize, usize)> = common::regex(pattern)
        .find_iter(text)
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(normal, vec![(0, 1), (2, 3)]);

    // find_not_empty: "1" at (0,1) is non-empty → kept. Next search at pos 1: \d* matches ""
    // at (1,1), find_not_empty rejects and advances past the empty match. At pos 2: \d*
    // matches "2" at (2,3), which is non-empty → kept. Both non-empty matches are yielded.
    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    let filtered: Vec<(usize, usize)> = not_empty
        .find_iter(text)
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(filtered, vec![(0, 1), (2, 3)]);
}

#[test]
fn find_not_empty_captures_iter() {
    // Same as find_not_empty_find_iter but using captures_iter to verify
    // the captures path also advances past empty matches.
    let pattern = r"(\d*)";
    let text = "1a2";

    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    let filtered: Vec<(usize, usize)> = not_empty
        .captures_iter(text)
        .map(|c| {
            let c = c.unwrap();
            let m = c.get(0).unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(filtered, vec![(0, 1), (2, 3)]);
}

#[test]
fn find_not_empty_fancy_path() {
    // Use a lookbehind to force the fancy/VM path, then verify find_not_empty works there too.
    // (?<=^)\d* matches an empty string of digits at the start of text.
    let pattern = r"(?<=^)\d*";
    let text = "hello";

    let normal = common::regex(pattern);
    assert_eq!(
        normal.find(text).unwrap().map(|m| (m.start(), m.end())),
        Some((0, 0)),
    );

    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(
        not_empty.find(text).unwrap().map(|m| (m.start(), m.end())),
        None,
    );
}

#[test]
fn find_not_empty_fancy_find_iter() {
    // Atomic group forces the fancy/VM path.
    // (?>\d*) behaves like \d* but via the backtracking VM.
    let pattern = r"(?>\d*)";
    let text = "1a2";

    // Normal mode: same as \d* — "1" at 0-1, "2" at 2-3
    // (empty matches adjacent to the previous match end are skipped by find_iter)
    let normal: Vec<(usize, usize)> = common::regex(pattern)
        .find_iter(text)
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(normal, vec![(0, 1), (2, 3)]);

    // find_not_empty with the fancy/VM path: the VM's unanchored search loop
    // (Split/Any/Jmp preamble) allows it to advance past positions where the
    // pattern would produce an empty match. So unlike the Wrap path, the VM
    // at pos 1 rejects the empty match via OPTION_FIND_NOT_EMPTY but then
    // advances and finds "2" at (2,3). Both non-empty matches are yielded.
    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    let filtered: Vec<(usize, usize)> = not_empty
        .find_iter(text)
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(filtered, vec![(0, 1), (2, 3)]);
}

#[test]
fn find_not_empty_trailing_lookahead_with_variable_group0() {
    // \d*(?=x) optimizes to (\d*)x with explicit_capture_group_0.
    // The user-visible match is explicit group 0 (\d*). When \d* matches empty,
    // find_not_empty should reject the match even though the physical match
    // (including the "x") is non-empty.
    let pattern = r"\d*(?=x)";
    let text = "xhello";

    // Normal mode: matches empty \d* followed by lookahead for x → match at (0, 0)
    let normal = common::regex(pattern);
    assert_eq!(
        normal.find(text).unwrap().map(|m| (m.start(), m.end())),
        Some((0, 0)),
    );

    // find_not_empty: the user-visible match (group 0) is empty → rejected
    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(
        not_empty.find(text).unwrap().map(|m| (m.start(), m.end())),
        None,
    );

    // But with digits before the x, the match is non-empty → accepted
    let text_with_digits = "12xhello";
    assert_eq!(
        not_empty
            .find(text_with_digits)
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 2)),
    );
}

#[test]
fn find_not_empty_alternation_with_empty_branch() {
    // (?:|a|b) can match empty, "a", or "b". Without find_not_empty, the empty branch wins
    // at position 0 (leftmost, first alternative). With find_not_empty, the empty match at
    // position 0 must be skipped, and the pattern should then find "a" or "b".
    let pattern = r"(?:|a|b)";

    // Normal mode: empty match at position 0
    let normal = common::regex(pattern);
    assert_eq!(
        normal.find("a").unwrap().map(|m| (m.start(), m.end())),
        Some((0, 0)),
    );

    // find_not_empty mode: empty match rejected; "a" found instead
    let not_empty = RegexBuilder::new(pattern)
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(
        not_empty.find("a").unwrap().map(|m| (m.start(), m.end())),
        Some((0, 1)),
    );
    assert_eq!(
        not_empty.find("b").unwrap().map(|m| (m.start(), m.end())),
        Some((0, 1)),
    );
    assert_eq!(
        not_empty.find("c").unwrap().map(|m| (m.start(), m.end())),
        None,
    );
}

#[test]
fn find_not_empty_with_keep_out() {
    // The find_not_empty check compares what the engine consumed, regardless of the match reported,
    // which could be affected by \K.
    let not_empty = RegexBuilder::new(r"a\Kb")
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(
        not_empty.find("ab").unwrap().map(|m| (m.start(), m.end())),
        Some((1, 2)),
    );

    // `ab\K` physically consumes "ab" (ix advances to 2), so it is accepted as non-empty.
    // `\K` resets saves[0] to 2, giving the reported span (2, 2).
    let not_empty_abk = RegexBuilder::new(r"ab\K")
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(
        not_empty_abk
            .find("ab")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((2, 2)),
    );
}

#[test]
fn find_not_empty_with_continue_from_previous_match_end() {
    // \G\d+ with find_not_empty: only matches where the previous match ended and
    // the match is non-empty. On "1122 33", \G matches at position 0; "1122" is
    // consumed (non-empty → accepted). The next call starts at pos=4 (space),
    // \G succeeds but \d+ fails → no further matches.
    let not_empty = RegexBuilder::new(r"\G\d+")
        .find_not_empty(true)
        .build()
        .unwrap();
    let matches: Vec<_> = not_empty
        .find_iter("1122 33")
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(matches, vec![(0, 4)]);

    // \G\d* can produce an empty match after the digits run out. find_not_empty
    // must reject that empty match. On "1122 33", after the non-empty "1122"
    // match the next attempt is at position 4 (space); \G\d* would match empty
    // there, but find_not_empty rejects it, so no further matches are produced.
    let not_empty_star = RegexBuilder::new(r"\G\d*")
        .find_not_empty(true)
        .build()
        .unwrap();
    let matches_star: Vec<_> = not_empty_star
        .find_iter("1122 33")
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(matches_star, vec![(0, 4)]);
}

#[test]
fn find_not_empty_with_continue_from_previous_match_end_and_keep_out() {
    // \G..\K produces a zero-length reported span (saves[0] reset to after the
    // two consumed bytes), but physically consumes two characters. With
    // find_not_empty the check is `ix == match_attempt_start`: since two bytes
    // were consumed, ix > match_attempt_start and the match is accepted despite
    // the reported span being zero-length.
    let not_empty = RegexBuilder::new(r"\G..\K")
        .find_not_empty(true)
        .build()
        .unwrap();
    let matches: Vec<_> = not_empty
        .find_iter("aabbcc")
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    // Each match physically consumes 2 bytes; \K resets the reported start to
    // the physical end, yielding zero-length spans. The iterator advances by 1
    // after each zero-length match (OPTION_NOT_CONTINUED_FROM_PREVIOUS_MATCH), so the pattern
    // matches at positions (2,2) and (5,5), mirroring the behavior without find_not_empty.
    assert_eq!(matches, vec![(2, 2), (5, 5)]);
}

#[test]
fn find_not_empty_with_anchored_pattern() {
    // ^-anchored patterns with find_not_empty go through the VM path (because
    // find_not_empty forces the VM) but do NOT emit a SplitUnanchored preamble
    // (the pattern is compiled as anchored). match_attempt_start stays at pos,
    // so ix == match_attempt_start still correctly detects the empty match.
    let not_empty = RegexBuilder::new(r"^\d*")
        .find_not_empty(true)
        .build()
        .unwrap();

    // No leading digits → empty match at position 0 → rejected
    assert_eq!(
        not_empty
            .find("hello")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        None,
    );

    // Leading digits → non-empty match at position 0 → accepted
    assert_eq!(
        not_empty
            .find("123hello")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 3)),
    );
}

// --- Optimization-tiering interaction with find_not_empty ------------------
// The tests below pin the behavior that the optimization pass must not make a
// `find_not_empty` pattern delegatable: the delegated (Wrap) path has no way
// to reject empty matches, so the KeepOut (\K) and trailing-lookahead rewrites
// are skipped under `find_not_empty`. The safe rewrites (nested-repeat
// simplification and ambiguous-concat-repeat rewriting) are still applied.

#[test]
fn find_not_empty_keeps_trailing_lookahead_on_vm() {
    // `a(?=b)` is easy when optimized (the trailing lookahead is hoisted and
    // the prefix wrapped in an explicit capture group, delegating to
    // regex-automata). Under `find_not_empty` it must stay on the VM.
    let re = RegexBuilder::new(r"a(?=b)")
        .find_not_empty(true)
        .optimize(true)
        .build()
        .unwrap();
    let debug = format!("{}", fancy_regex::DebugRegex(&re));
    assert!(
        debug.contains("Lit(\"a\")"),
        "expected VM instructions, got: {debug}"
    );
    assert!(
        !debug.contains("wrapped Regex"),
        "find_not_empty pattern must not delegate: {debug}"
    );
}

#[test]
fn find_not_empty_still_applies_safe_rewrites() {
    // Disabling optimization entirely skips even the safe rewrites, so the two
    // settings differ when the pattern has nested repeats.
    let with_rewrites = RegexBuilder::new(r"(?:x+)+")
        .find_not_empty(true)
        .optimize(true)
        .build()
        .unwrap();
    let without_rewrites = RegexBuilder::new(r"(?:x+)+")
        .find_not_empty(true)
        .optimize(false)
        .build()
        .unwrap();
    assert_ne!(
        format!("{}", fancy_regex::DebugRegex(&with_rewrites)),
        format!("{}", fancy_regex::DebugRegex(&without_rewrites)),
        "safe rewrites should still apply under find_not_empty when optimize is on"
    );
}

#[test]
fn find_not_empty_rejects_empty_matches_end_to_end() {
    // Empty matches must be rejected at runtime for patterns the optimization
    // pass would otherwise make delegatable (trailing lookahead).
    let re = RegexBuilder::new(r"a(?=b)")
        .find_not_empty(true)
        .build()
        .unwrap();
    // "a" matches the lookahead position but consumes nothing -> rejected.
    assert_eq!(re.find("a").unwrap(), None);
    // "ab" -> real match "a".
    assert_eq!(re.find("ab").unwrap().map(|m| m.as_str()), Some("a"));
    // "ac" -> lookahead fails -> no match.
    assert_eq!(re.find("ac").unwrap(), None);

    // An alternation with an empty branch: the empty branch must be skipped
    // in favor of the non-empty one.
    let re_alt = RegexBuilder::new(r"(?:|a)")
        .find_not_empty(true)
        .build()
        .unwrap();
    assert_eq!(re_alt.find("a").unwrap().map(|m| m.as_str()), Some("a"));
    assert_eq!(re_alt.find("").unwrap(), None);
}

#[test]
fn find_not_empty_rejects_consumed_empty_not_reported_empty() {
    // `find_not_empty` rejects matches that consume nothing, but it checks the
    // *consumed* length (`ix == match_attempt_start`), not the reported span.
    // So a pattern whose reported match is empty but which consumed input —
    // e.g. `\K` after a prefix — is NOT rejected. This pins that nuance so the
    // behavior can't be silently changed by future edits to the rejection
    // logic.
    let re = RegexBuilder::new(r#"\w+:\s*"\K[^"]*"#)
        .find_not_empty(true)
        .build()
        .unwrap();
    // Consumes `word: "` (7 bytes), then \K resets the reported start to 7 and
    // `[^"]*` matches nothing -> reported match is empty but was consumed, so
    // it is NOT rejected.
    assert_eq!(
        re.find(r#"word: ""#).unwrap().map(|m| (m.start(), m.end())),
        Some((7, 7))
    );
    // A real match still works.
    assert_eq!(
        re.find(r#"word: "hi""#).unwrap().map(|m| m.as_str()),
        Some("hi")
    );
}

#[test]
fn failed_prev_match_end_anchor_keeps_trying() {
    // The repeat after `\A` still has to give back what it took
    assert_eq!(find(r"\Aa*\G", "aa"), Some((0, 0)));
    assert_eq!(find(r"\Aa*\Ga*b", "aab"), Some((0, 3)));
    assert_eq!(find(r"\A.?\G\w", "ab"), Some((0, 1)));

    // A `\G` in a lookbehind can match from a later start position
    let find_from = |re: &str, text: &str, pos: usize| {
        let mat = common::regex(re).find_from_pos(text, pos).unwrap();
        mat.map(|m| (m.start(), m.end()))
    };
    assert_eq!(find_from(r"(?<=\Ga)b", "xab", 1), Some((2, 3)));
    assert_eq!(find_from(r"(?<=\G.)c", "abc", 1), Some((2, 3)));
    assert_eq!(find_from(r"(?<=\Ga)b", "xaab", 1), None);

    // An optional repeat can be skipped at a later start position
    assert_eq!(find(r"(?:a*+\G)??b", "ab"), Some((1, 2)));
    assert_eq!(find(r"(?:\Gc)?b", "ab"), Some((1, 2)));

    // `\G` itself still only matches at the start of the search
    assert_eq!(find(r"a*+\G", "ab"), None);
    assert_eq!(find(r"\Gb", "ab"), None);
}

#[test]
fn find_from_pos_past_end_wrap() {
    let re = RegexBuilder::new(r"^(<{7})(?:\s+(\S.*?))?$\n?")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.find_from_pos("ab", 12);
    assert_matches!(result, Ok(None));
}

#[test]
fn find_from_pos_past_end_fancy() {
    let re = RegexBuilder::new(r"(?<=a)b")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.find_from_pos("ab", 12);
    assert_matches!(result, Ok(None));
}

#[test]
fn find_from_pos_at_end_still_runs() {
    let re = RegexBuilder::new("$").oniguruma_mode(true).build().unwrap();
    let result = re.find_from_pos("ab", 2).unwrap();
    assert!(result.is_some(), "pattern `$` must match at end-of-text");
}

#[test]
fn oniguruma_hyphen_and_tilde_in_class() {
    // (class, characters it matches, characters it doesn't match), as in Oniguruma 6.9
    let cases = [
        // `-` as the end of a range
        ("[+--]", "+,-", "*."),
        ("[+--a]", "+,-a", "."),
        // `-` as the start of a range
        ("[--/]", "-./", ",0"),
        ("[^--/]", ",0", "-./"),
        ("[---]", "-", ",."),
        ("[a-c--/]", "abc-./", ",d"),
        // `-` that can't be in a range
        ("[a-]", "a-", "b"),
        ("[a-c-e]", "abc-e", "d"),
        ("[a-&&-a]", "a-", "b&"),
        // `]` as the start of a range
        ("[]-a]", "]^_`a", r"-\b"),
        // `~~` is not an operator
        ("[a~~b]", "a~b", "c"),
    ];
    for (class, matching, not_matching) in cases {
        let re = RegexBuilder::new(class)
            .oniguruma_mode(true)
            .build()
            .unwrap();
        for c in matching.chars() {
            assert!(re.is_match(&c.to_string()).unwrap(), "{class} on {c}");
        }
        for c in not_matching.chars() {
            assert!(!re.is_match(&c.to_string()).unwrap(), "{class} on {c}");
        }
    }
}

#[test]
fn oniguruma_posix_brackets_are_unicode() {
    // (class, characters it matches, characters it doesn't match), as in Oniguruma 6.9
    let cases = [
        ("[[:alnum:]]", "aé٣Ⅷ", "_-²"),
        ("[[:alpha:]]", "aéあⅧ", "1_٣"),
        ("[[:^alpha:]]", "1_٣", "aéあ"),
        ("[^[:alpha:]]", "1_٣", "aéあ"),
        ("[[:ascii:]]", "a~\x7F", "é\u{80}"),
        ("[[:blank:]]", " \t\u{A0}\u{3000}", "\na"),
        ("[[:cntrl:]]", "\0\x7F\u{85}", "a\u{200B}"),
        ("[[:digit:]]", "1٣", "a²"),
        ("[[:graph:]]", "aé€\u{200B}", " \t\u{A0}\u{378}"),
        ("[[:lower:]]", "aéª", "AÉ1"),
        ("[[:print:]]", "aé \u{A0}", "\t\u{85}\u{2028}"),
        ("[[:punct:]]", "!$€。", "a1 "),
        ("[[:space:]]", " \n\u{85}\u{3000}", "a\u{200B}"),
        ("[[:upper:]]", "AÉⅧ", "aé1"),
        ("[[:word:]]", "aé_٣\u{301}", "-²"),
        ("[[:xdigit:]]", "09afAF", "gＡ٣"),
        // with other items
        ("[_[:upper:]-z]", "_É-z", "aé"),
        ("[[:alpha:]&&[^é]]", "aあ", "é1"),
    ];
    for (class, matching, not_matching) in cases {
        let re = RegexBuilder::new(class)
            .oniguruma_mode(true)
            .build()
            .unwrap();
        for c in matching.chars() {
            assert!(re.is_match(&c.to_string()).unwrap(), "{class} on {c:?}");
        }
        for c in not_matching.chars() {
            assert!(!re.is_match(&c.to_string()).unwrap(), "{class} on {c:?}");
        }
    }

    // Without Oniguruma mode they only match ASCII, as in the regex crate
    let re = RegexBuilder::new("[[:alpha:]]").build().unwrap();
    assert!(re.is_match("a").unwrap());
    assert!(!re.is_match("é").unwrap());
}

#[test]
fn oniguruma_posix_brackets_with_posix_is_ascii() {
    // (pattern, haystack, expected match)
    let cases = [
        ("[[:alpha:]]+", "aéb", Some("a")),
        ("[[:^alpha:]]+", "1é_a", Some("1é_")),
        ("[^[:alpha:]]+", "1é_a", Some("1é_")),
        ("[_[:alnum:]]+", "a_1٣", Some("a_1")),
        ("[[:upper:]]", "ÉA", Some("A")),
        ("[[:word:]]+", "a_é", Some("a_")),
        ("[[:space:]]", "\u{3000}", None),
        // other Unicode classes still match non-ASCII
        (r"[\p{Alphabetic}[:digit:]]+", "é1٣", Some("é1")),
        (r"\w+", "aé", Some("aé")),
    ];
    for (pattern, haystack, expected) in cases {
        let re = RegexBuilder::new(pattern)
            .oniguruma_mode(true)
            .oniguruma_posix_is_ascii(true)
            .build()
            .unwrap();
        let found = re.find(haystack).unwrap().map(|m| m.as_str());
        assert_eq!(found, expected, "{pattern} on {haystack:?}");
    }
}

#[test]
fn oniguruma_properties_ignore_case_insensitive_flag() {
    // (regex, characters it matches, characters it doesn't match), as in Oniguruma 6.9
    let cases = [
        (r"(?i)\p{Lu}", "AÉΣ", "aéσ1"),
        (r"(?i)\P{Lu}", "aéσ1", "AÉΣ"),
        (r"(?i)\p{^Lu}", "aéσ1", "AÉΣ"),
        (r"(?i)\p{Ll}", "aéσ", "AÉΣ1"),
        (r"(?i)\P{Ll}", "AÉΣ1", "aéσ"),
        (r"(?i)\p{Upper}", "AÉ", "aé"),
        (r"(?i)\p{Lower}", "aé", "AÉ"),
        (r"(?i:\p{Lu})", "A", "a"),
        // only the property ignores the flag
        (r"(?i)b|\p{Lu}", "bBA", "a"),
        // in a class, the flag still applies
        (r"(?i)[\p{Lu}]", "Aa", "1"),
        (r"(?i)[^\p{Lu}]", "1", "Aa"),
    ];
    for (re, matching, not_matching) in cases {
        let regex = RegexBuilder::new(re).oniguruma_mode(true).build().unwrap();
        for c in matching.chars() {
            assert!(regex.is_match(&c.to_string()).unwrap(), "{re} on {c:?}");
        }
        for c in not_matching.chars() {
            assert!(!regex.is_match(&c.to_string()).unwrap(), "{re} on {c:?}");
        }
    }

    // A backreference to the property still ignores case
    let re = RegexBuilder::new(r"(?i)(\p{Lu})-\1")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    assert!(re.is_match("A-a").unwrap());
    assert!(!re.is_match("a-A").unwrap());

    // Without Oniguruma mode the flag applies, as in the regex crate
    let re = RegexBuilder::new(r"(?i)\p{Lu}").build().unwrap();
    assert!(re.is_match("a").unwrap());
}

#[test]
fn oniguruma_swapped_quantifier_order_is_possessive() {
    let re = RegexBuilder::new("x{3,0}x")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.find_from_pos("xx", 0).unwrap();
    assert!(
        result.is_none(),
        "swapped quantifier order in Oniguruma mode should make it possessive"
    );
}

#[test]
fn oniguruma_question_mark_after_swapped_quantifier() {
    let find = |re: &str, text: &str| {
        let re = RegexBuilder::new(re).oniguruma_mode(true).build().unwrap();
        re.find(text).unwrap().map(|m| (m.start(), m.end()))
    };

    // `a{3,2}` is a possessive `a{2,3}`, and the `?` makes it optional
    assert_eq!(find("a{3,2}?", ""), Some((0, 0)));
    assert_eq!(find("a{3,2}?", "aaa"), Some((0, 3)));
    assert_eq!(find("a{3,2}?b", "b"), Some((0, 1)));
    assert_eq!(find("a{3,2}?a", "aaa"), Some((0, 1)));
    assert_eq!(find("(?:ab){3,2}?", "ababab"), Some((0, 6)));
    assert_eq!(find("a{3,2}??", "aa"), Some((0, 0)));
    assert_eq!(find(r"(a)\1{3,2}?", "a"), Some((0, 1)));
    assert_eq!(find(r"(a)\1{3,2}?", "aaaa"), Some((0, 4)));

    // An interval in order is still lazy
    assert_eq!(find("a{2,3}?", "aaa"), Some((0, 2)));
}

#[test]
fn oniguruma_question_mark_after_fixed_quantifier() {
    let find = |re: &str, text: &str| {
        let re = RegexBuilder::new(re).oniguruma_mode(true).build().unwrap();
        re.find(text).unwrap().map(|m| (m.start(), m.end()))
    };

    // `a{3}?` is `(?:a{3})?`, not a lazy `a{3}`
    assert_eq!(find("a{3}?", "aa"), Some((0, 0)));
    assert_eq!(find("a{3}?", "aaa"), Some((0, 3)));
    assert_eq!(find("a{3}?b", "aab"), Some((2, 3)));
    assert_eq!(find("(?:ab){2}?", "ab"), Some((0, 0)));
    assert_eq!(find("a{3}??", "aaa"), Some((0, 0)));
    assert_eq!(find("a{2}?{2}", "aaa"), Some((0, 2)));
    assert_eq!(find(r"(a)\1{2}?", "aa"), Some((0, 1)));

    // `{3,3}` is still lazy
    assert_eq!(find("a{3,3}?", "aa"), None);
}

#[test]
fn oniguruma_plus_after_lazy_quantifier() {
    // Oniguruma reads `a*?+` as `(?:a*?)+`, which isn't supported, so it is
    // rejected rather than being made possessive
    for re in ["a*?+b", "a+?+", "a??+b", "(?:ab)+?+", r"(a)\1*?+$"] {
        let result = RegexBuilder::new(re).oniguruma_mode(true).build();
        assert!(
            matches!(result, Err(Error::ParseError(_, ParseError::InvalidRepeat))),
            "{}: {:?}",
            re,
            result
        );
    }

    // A greedy quantifier can still be possessive
    let re = RegexBuilder::new("a*+a")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    assert!(!re.is_match("aaa").unwrap());

    // Without Oniguruma mode `a*?+` is still a possessive lazy repeat
    let re = RegexBuilder::new("a*?+b").build().unwrap();
    let m = re.find("aaab").unwrap().unwrap();
    assert_eq!((m.start(), m.end()), (3, 4));
}

#[test]
fn oniguruma_plus_after_quantifier() {
    let re = RegexBuilder::new("^x{2}+$")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.find_from_pos("xxxx", 0).unwrap();
    assert!(result.is_some(), "quantifier should be repeated");

    let re = RegexBuilder::new("^x{0,3}+$")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.find_from_pos("xx", 0).unwrap();
    assert!(result.is_some(), "quantifier should be repeated");
}

#[test]
fn oniguruma_empty_interval_is_literal() {
    let find = |re: &str, oniguruma_mode: bool, text: &str| {
        let re = RegexBuilder::new(re)
            .oniguruma_mode(oniguruma_mode)
            .build()
            .unwrap();
        re.find(text).unwrap().map(|m| (m.start(), m.end()))
    };

    assert_eq!(find("(?:ab){,}", true, "ab{,}"), Some((0, 5)));
    assert_eq!(find(r"(a)\1{,}", true, "aa{,}"), Some((0, 5)));
    assert_eq!(find("a{,2}", true, "aaa"), Some((0, 2)));

    // Without Oniguruma mode `{,}` repeats like `*`
    assert_eq!(find("(?:ab){,}", false, "abab{,}"), Some((0, 4)));
}

#[test]
fn find_from_pos_startline_rejected_after_trailing_newline_at_eof() {
    let re = RegexBuilder::new("^")
        .oniguruma_mode(true)
        .multi_line(true)
        .build()
        .unwrap();
    let result = re.find_from_pos("ab\n", 3).unwrap();
    assert!(
        result.is_none(),
        "pattern `^` must not match at end-of-text after a trailing newline"
    );
}

#[test]
fn find_input_wrap_range_keeps_word_boundary_context() {
    assert_eq!(
        common::assert_find_input(r"\bat\b", "batter", 0, 1..3),
        None
    );
    assert_eq!(
        common::assert_find_input(r"\bat\b", "batter at", 0, 7..9),
        Some((7, 9))
    );
}

#[test]
fn find_input_wrap_range_handles_multiline_anchor_and_end_anchor() {
    assert_eq!(
        common::assert_find_input(r"(?m)^foo$", "xx\nfoo\nzz", 0, 3..6),
        Some((3, 6))
    );
    assert_eq!(common::assert_find_input(r"$", "ab", 0, 2..2), Some((2, 2)));
    assert_eq!(
        common::assert_find_input(r"\z", "ab", 0, 2..2),
        Some((2, 2))
    );
}

#[test]
fn find_input_fancy_range_allows_lookaround_outside_range() {
    assert_eq!(
        common::assert_find_input(r"(?=(foo))\1(?=bar)", "foobar", 0, 0..3),
        Some((0, 3))
    );
    assert_eq!(
        common::assert_find_input(r"(?<=foo)bar", "foobar", 3, 3..6),
        Some((3, 6))
    );
}

#[test]
fn find_iter_input_respects_range_for_empty_matches() {
    let re = common::regex(r"(?m)^");
    let text = "a\nb\n";
    let spans: Vec<_> = re
        .find_iter_input(RegexInput::new(text).range(2..4))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(spans, vec![(2, 2), (4, 4)]);
}

#[test]
fn find_input_text_boundary_overrides() {
    let re = RegexBuilder::new(r"\Afoo\z")
        .allow_input_assertion_overrides(true)
        .build()
        .unwrap();
    let re_bytes = RegexBuilder::new(r"\Afoo\z")
        .bytes_mode(BytesMode::Ascii)
        .allow_input_assertion_overrides(true)
        .build()
        .unwrap();
    assert_eq!(
        re.find_input(RegexInput::new("foo").start_text(false).end_text(false))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        None
    );
    assert_eq!(
        re_bytes
            .find_input(
                RegexInput::new("foo".as_bytes())
                    .start_text(false)
                    .end_text(false)
            )
            .unwrap()
            .map(|m| (m.start(), m.end())),
        None
    );
    assert_eq!(
        re.find_input(RegexInput::new("foo").start_text(true).end_text(true))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 3))
    );
    assert_eq!(
        re_bytes
            .find_input(
                RegexInput::new("foo".as_bytes())
                    .start_text(true)
                    .end_text(true)
            )
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 3))
    );
}

#[test]
fn find_iter_input_continue_from_previous_match_end_override() {
    let re = RegexBuilder::new(r"\G")
        .allow_input_assertion_overrides(true)
        .build()
        .unwrap();
    let re_bytes = RegexBuilder::new(r"\G")
        .bytes_mode(BytesMode::Ascii)
        .allow_input_assertion_overrides(true)
        .build()
        .unwrap();
    let text = "ab";
    let default_spans: Vec<_> = re
        .find_iter_input(RegexInput::new(text))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(default_spans, vec![(0, 0)]);
    let default_spans_bytes: Vec<_> = re_bytes
        .find_iter_input(RegexInput::new(text.as_bytes()))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(default_spans_bytes, default_spans);

    let forced_false_spans: Vec<_> = re
        .find_iter_input(RegexInput::new(text).continue_from_previous_match_end(false))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(forced_false_spans, vec![]);
    let forced_false_spans_bytes: Vec<_> = re_bytes
        .find_iter_input(RegexInput::new(text.as_bytes()).continue_from_previous_match_end(false))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(forced_false_spans_bytes, forced_false_spans);

    let forced_true_spans: Vec<_> = re
        .find_iter_input(RegexInput::new(text).continue_from_previous_match_end(true))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(forced_true_spans, default_spans);
    let forced_true_spans_bytes: Vec<_> = re_bytes
        .find_iter_input(RegexInput::new(text.as_bytes()).continue_from_previous_match_end(true))
        .map(|m| {
            let m = m.unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(forced_true_spans_bytes, forced_true_spans);
}

fn find(re: &str, text: &str) -> Option<(usize, usize)> {
    common::assert_find(re, text)
}

fn find_str_only(re: &str, text: &str) -> Option<(usize, usize)> {
    find_match(re, text).map(|m| (m.start(), m.end()))
}

fn find_match<'t>(re: &str, text: &'t str) -> Option<Match<'t>> {
    let regex = common::regex(re);
    let result = regex.find(text);
    assert!(
        result.is_ok(),
        "Expected find to succeed, but was {:?}",
        result
    );
    result.unwrap()
}

/// Build a regex with the seek pre-filter enabled.
fn seek_regex(re: &str) -> fancy_regex::Regex {
    let result = RegexBuilder::new(re).seek(true).build();
    assert!(
        result.is_ok(),
        "Expected regex '{}' to compile successfully with seek enabled, got {:?}",
        re,
        result.err()
    );
    result.unwrap()
}

#[test]
fn seek_backref_finds_match() {
    // The seek pattern inlines the group body ("abc") and jumps past irrelevant text.
    common::assert_seek_same(r"(abc)\1", "xxxabcabcyyy");
    common::assert_seek_same(r"(abc)\1", "xabcabcx");
}

#[test]
fn seek_overlapping_alternatives_finds_leftmost_match() {
    // https://github.com/rust-lang/regex/issues/1354
    let result = common::assert_seek_same(r".abb|b", "zabb");
    assert_eq!(result, Some((0, 4)));
}

#[test]
fn seek_negated_char_class_optional_finds_leftmost_match() {
    // https://github.com/rust-lang/regex/issues/1345
    let result = common::assert_seek_same(r"[^()]*(?:\([^()]*\))?[^()]*:", "$(:):");
    assert_eq!(result, Some((0, 5)));
}

#[test]
fn seek_backref_no_match() {
    common::assert_seek_same(r"(abc)\1", "xxxyyy");
    common::assert_seek_same(r"(abc)\1", "abcxabc");
}

#[test]
fn seek_matches_identical_to_default() {
    let cases: &[(&str, &str)] = &[
        // backref patterns
        (r"(\w+) \1", "hello hello world"),
        (r"(\w+) \1", "no match here"),
        (r"(a|b)\1", "aabb"),
        // the backref does not check the word boundary again
        (r"(\bb)\1", "a bb"),
        (r"(a\B)\1", "aa"),
        // `[^a]` captures `A`
        (r"([^a])(?i:\1)", "Aa"),
        // lookahead
        (r"foo(?=bar)", "foobar"),
        (r"foo(?=bar)", "foobaz"),
        // lookbehind
        (r"(?<=foo)bar", "foobar"),
        (r"(?<=foo)bar", "bazbar"),
        // long haystack with rare match
        (
            r"(xyz)\1",
            &format!("{}{}", "abcdefghij".repeat(1000), "xyzxyz"),
        ),
        // long haystack with no match
        (r"(xyz)\1", &"abcdefghij".repeat(1000)),
        // literals
        (r"(?<=)\nbaz", "foobar\nbaz\ntest"),
        (r"(?<=)\tbaz", "foobar\n\tbaz\n\ttest"),
    ];
    for (re, text) in cases {
        common::assert_seek_same(re, text);
    }
}

#[test]
fn seek_find_iter_matches_identical_to_default() {
    let re = r"(\w+) \1";
    let text = "the the cat sat on on the mat mat";

    let default_matches: Vec<_> = common::regex(re)
        .find_iter(text)
        .map(|m| m.unwrap())
        .map(|m| (m.start(), m.end()))
        .collect();
    let seek_matches: Vec<_> = seek_regex(re)
        .find_iter(text)
        .map(|m| m.unwrap())
        .map(|m| (m.start(), m.end()))
        .collect();
    assert_eq!(default_matches, seek_matches);
}

/// Seeking to a pattern whose first atom is a `\xFF` byte escape must work in
/// both Unicode and Ascii bytes mode. In Unicode mode the escape parses to an
/// easy `Literal` (handled by the `to_str` path); in Ascii mode it parses to a
/// hard `LiteralBytes` node that goes through the seek-pattern arm which
/// interpolates the byte length into the emitted `(?s:.{0,N}?)` placeholder.
#[test]
fn seek_pattern_starting_with_byte_escape() {
    // Unicode mode: \xFF is the "ÿ" character, easy to delegate.
    let no_seek = RegexBuilder::new(r"(\xFF)\1")
        .seek(false)
        .build()
        .unwrap()
        .find("abcÿÿ")
        .unwrap()
        .unwrap();
    let seek = RegexBuilder::new(r"(\xFF)\1")
        .seek(true)
        .build()
        .unwrap()
        .find("abcÿÿ")
        .unwrap()
        .unwrap();
    assert_eq!((no_seek.start(), no_seek.end()), (seek.start(), seek.end()));
    // "abcÿÿ": ÿ is U+00FF (2 UTF-8 bytes each), so the match spans bytes 3..7.
    assert_eq!((no_seek.start(), no_seek.end()), (3, 7));

    // Ascii mode: \xFF is a hard `LiteralBytes` node.
    let re = RegexBuilder::new(r"(\xFF)\1")
        .bytes_mode(BytesMode::Ascii)
        .seek(true)
        .build()
        .unwrap();
    let m = re.find(b"abc\xff\xff").unwrap().unwrap();
    assert_eq!((m.start(), m.end()), (3, 5));
}

#[test]
fn seek_whole_pattern_recursion_preserves_match() {
    assert_eq!(
        common::assert_seek_same(r"a(?:\g<0>)?b", "aabb"),
        Some((0, 4))
    );
}

#[test]
fn seek_conditional_empty_branches_preserve_matches() {
    for (pattern, haystack, expected) in [
        (r"(a)?b(?(1)c)", "b abc", vec![(0, 1), (2, 5)]),
        (r"(a)?b(?(1)c|)", "b abc", vec![(0, 1), (2, 5)]),
        (r"(a)?b(?(1)|c)", "ab bc", vec![(0, 2), (3, 5)]),
    ] {
        for seek in [false, true] {
            let re = RegexBuilder::new(pattern).seek(seek).build().unwrap();
            let matches: Vec<_> = re
                .find_iter(haystack)
                .map(|m| m.map(|m| (m.start(), m.end())).unwrap())
                .collect();
            assert_eq!(matches, expected, "{pattern:?}, seek={seek}");
        }
    }
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind() {
    let p = r"(?<=(\G|(?m:^)\s*\*?)\s*)x";
    let re = common::regex(p);
    let m = re.find("* x").unwrap().unwrap();
    assert_eq!(m.start(), 2);
    assert_eq!(m.end(), 3);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind_match_at_bol_optional_whitespace_and_asterisk() {
    let re = common::regex(r"(?<=(\G|^\s*\*?)\s*)(?i:(todo\b:?)|(fixme\b:?)|(note\b:?))");
    let tests = vec![
        ("TODO: fix this", Some((0, 5))),
        ("# TODO: fix this", None),
        ("* note", Some((2, 6))),
    ];

    for (text, expected) in tests {
        match expected {
            Some((start, end)) => {
                let m = re.find(text).unwrap().unwrap();
                assert_eq!(m.start(), start, "{}", text);
                assert_eq!(m.end(), end, "{}", text);
                assert_eq!(m.as_str(), &text[start..end], "{}", text);
            }
            None => {
                assert!(re.find(text).unwrap().is_none(), "{}", text);
            }
        }
    }
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind_respects_unicode_and_bytes_mode() {
    // A hard variable-length lookbehind routes its reverse DFA through
    // `compile_hard_variable_lookbehind`, which must honour the caller's Unicode
    // and bytes-mode settings rather than regex-automata's defaults, just like
    // the other delegated engines.
    //
    // The backreference makes the lookbehind hard; the seek pattern contains
    // `\w+`, which is unicode/ascii-sensitive.  Without the syntax config the
    // reverse DFA would use regex-automata's defaults while the forward
    // capture-extraction engine below uses the configured ones.
    let pattern = r"(?<=(\w+)\1)x";
    let ascii = RegexBuilder::new(pattern)
        .bytes_mode(BytesMode::Ascii)
        .build()
        .unwrap();
    // ASCII \w cannot match the two bytes of 'é', so the lookbehind fails.
    assert_eq!(
        ascii
            .find("\u{e9}\u{e9}x")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        None
    );
    let unicode = RegexBuilder::new(pattern).build().unwrap();
    assert_eq!(
        unicode
            .find("\u{e9}\u{e9}x")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((4, 5))
    );
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn hard_variable_lookbehind_negated_class_ascii() {
    // \W is a negated class: Unicode \W is a *subset* of ASCII \W (because
    // Unicode \w includes non-ASCII letters).  In ASCII bytes mode the reverse
    // DFA must use ASCII \W, otherwise it can miss candidate start positions
    // that the verification step would otherwise accept.
    let pattern = r"(?<=(\W+)\1)x";
    // 'é' is a non-ASCII word char: ASCII \W matches its bytes, Unicode \W does
    // not.  With a backreference the lookbehind is hard.
    let ascii = RegexBuilder::new(pattern)
        .bytes_mode(BytesMode::Ascii)
        .build()
        .unwrap();
    assert_eq!(
        ascii
            .find("\u{e9}\u{e9}x")
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((4, 5))
    );
}

#[test]
fn oniguruma_octal_escape_or_backreference() {
    let find = |re: &str, text: &str| {
        let re = RegexBuilder::new(re).oniguruma_mode(true).build().unwrap();
        re.find(text).unwrap().map(|m| (m.start(), m.end()))
    };

    // octal escapes
    assert_eq!(find(r"\101", "xAx"), Some((1, 2)));
    assert_eq!(find(r"\0", "x\0"), Some((1, 2)));
    assert_eq!(find(r"\052+", "x**"), Some((1, 3)));
    assert_eq!(find(r"(?i)\101", "xa"), Some((1, 2)));
    assert_eq!(find(r"\1234*", "xS44"), Some((1, 4)));
    assert_eq!(find(r"[\044-\047]+", "a$%&'b"), Some((1, 5)));
    assert_eq!(find(r"[\135]", "a]"), Some((1, 2)));
    assert_eq!(find(r"[a\055z]+", "a-z.b"), Some((0, 3)));
    // the digits `8` and `9` are not octal
    assert_eq!(find(r"\18", "x\u{1}8"), Some((1, 3)));
    assert_eq!(find(r"\81", "x81"), Some((1, 3)));

    // a number is only a backreference if that many groups come before it
    assert_eq!(find(r"(a)\1", "aa"), Some((0, 2)));
    assert_eq!(find(r"\12", "x\n"), Some((1, 2)));
    assert_eq!(find(r"()()()()()()()()()()\10", "a"), Some((0, 0)));
    assert_eq!(find(r"()()()()()()()()()\10", "a\u{8}"), Some((1, 2)));
    assert_eq!(find(r"(a)()()()()()()()()(b)\10", "abb"), Some((0, 3)));

    // The regular expression from the issue about octal escapes, with some text matching it
    let re =
        RegexBuilder::new(r"[\042\223\224\262\263\271]{2}\S{0,16}[\042\223\224\262\263\271]{2}")
            .oniguruma_mode(true)
            .build()
            .unwrap();
    let text = "see \"\"quoted\u{93}\u{94} here";
    assert_eq!(
        re.find(text).unwrap().map(|m| &text[m.start()..m.end()]),
        Some("\"\"quoted\u{93}\u{94}")
    );

    // too big for a byte
    assert!(RegexBuilder::new(r"\400")
        .oniguruma_mode(true)
        .build()
        .is_err());
}

#[test]
fn end_text_ignore_trailing_newlines_followed_by_more() {
    // `\Z` does not consume the newlines after it, so the rest of the pattern can still match them
    for (pattern, haystack, expected) in [
        (r"a\Z\n", "a\n", Some((0, 2))),
        (r"\Z\n", "a\n", Some((1, 2))),
        (r"\w\Z\b", "a b\n", Some((2, 3))),
        (r"(?:x|\Z)\s", "a\n", Some((1, 2))),
        (r"(?:\n\Z){2}", "a\n\n", Some((1, 3))),
        (r"(\n\Z)\1", "a\n\n", Some((1, 3))),
        (r"(?R)a\Z\r\n", "a\r\n", Some((0, 3))),
        (r"a\Z", "ab a\n", Some((3, 4))),
        (r"a\Z\n", "a\nb", None),
    ] {
        let found = common::assert_seek_same(pattern, haystack);
        assert_eq!(found, expected, "{pattern} on {haystack:?}");
    }
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn end_text_ignore_trailing_newlines_in_hard_variable_lookbehind() {
    // `\Z` also matches before the trailing newlines, not only at the end of the text
    assert_eq!(find(r"(a+)(?<=\1\Z)", "aa\n"), Some((0, 2)));
    assert_eq!(find(r"(a+)(?<=\1\Z)\n", "aa\n"), Some((0, 3)));
    assert_eq!(find(r"(a+)(?<!\1\Z)\n", "aa\n"), None);
    assert_eq!(find(r"(?R)(a+)(?<=\1\Z)\r\n", "aa\r\n"), Some((0, 4)));
    assert_eq!(find(r"(a+)(?<=\1\Z)", "aa"), Some((0, 2)));
    assert_eq!(find(r"(a+)(?<=\1\Z)", "aa\nb"), None);
}
