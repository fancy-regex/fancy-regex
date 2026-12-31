use fancy_regex::{
    BytesMode, Captures, CompileError, Error, Expander, Match, RegexBuilder, RegexInput, Result,
};
use matches::assert_matches;
use std::borrow::Cow;
use std::ops::Index;
use std::ops::Range;

mod common;

#[test]
fn capture_names() {
    let regex = common::regex("(?<foo>)()(?P<bar>)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(capture_names, vec![None, Some("foo"), None, Some("bar")]);
}

#[test]
fn capture_names_with_zero_repeated_named_group() {
    let regex = common::regex("(?<n>a){0}");
    let names: Vec<_> = regex.capture_names().collect();
    assert_eq!(names, vec![None, Some("n")]);

    let regex = common::regex("(?<n>a){0,0}");
    let names: Vec<_> = regex.capture_names().collect();
    assert_eq!(names, vec![None, Some("n")]);
}

#[test]
fn capture_names_with_duplicate_group_names() {
    let regex = common::regex("(?<a>x)(?<b>y)(?<a>z)");
    let names: Vec<_> = regex.capture_names().collect();
    assert_eq!(names, vec![None, Some("a"), Some("b"), Some("a")]);
    assert_eq!(regex.captures_len(), 4);

    let captures = regex.captures("xyz").unwrap().unwrap();
    assert_eq!(captures.name("a").map(|m| m.as_str()), Some("z"));
    assert_eq!(captures.name("b").map(|m| m.as_str()), Some("y"));
}

#[test]
fn subroutine_call_to_duplicate_group_name_is_rejected() {
    // A subroutine call by name has no defined meaning when several capture
    // groups share that name, so it must not silently resolve to one of them
    // (previously the last). The parser leaves it unresolved and the analyzer
    // reports the target as not found.
    let err = fancy_regex::Regex::new(r"(?<a>x)(?<a>y)\g<a>").unwrap_err();
    match err {
        fancy_regex::Error::CompileError(_) => {}
        other => panic!("expected CompileError for ambiguous subroutine call, got {other:?}"),
    }

    // A subroutine call to a name with a single group still resolves and compiles.
    assert!(fancy_regex::Regex::new(r"(?<b>x)\g<b>").is_ok());
    // A recursive self-referential subroutine (single name) still compiles.
    assert!(fancy_regex::Regex::new(r"(?<foo>a|\(\g<foo>\))").is_ok());
}

#[test]
fn backref_to_duplicate_group_name() {
    // A backref by name matches the text captured by any group with that
    // name (Oniguruma semantics), e.g. one group per alternative.
    let regex = common::regex(r"(?:(?<n>a)|(?<n>b))\k<n>");
    assert!(regex.is_match("aa").unwrap());
    assert!(regex.is_match("bb").unwrap());
    assert!(!regex.is_match("ab").unwrap());
    assert!(!regex.is_match("ba").unwrap());

    // When several groups with the name participated, each repetition of
    // the backref may match any of them.
    let regex = common::regex(r"(?<n>a)(?<n>b)(\k<n>)+");
    let m = regex.find("abbaab").unwrap().unwrap();
    assert_eq!((m.start(), m.end()), (0, 6));

    // A backref between two definitions only sees the earlier group.
    let regex = common::regex(r"(?<n>a)\k<n>(?<n>b)");
    assert!(regex.is_match("aab").unwrap());
    assert!(!regex.is_match("abb").unwrap());

    // Quantified and case-insensitive backrefs behave the same way.
    let regex = common::regex(r"(?:(?<n>a)|(?<n>b))\k<n>+");
    assert!(regex.is_match("aaa").unwrap());
    assert!(regex.is_match("bbb").unwrap());
    let regex = common::regex(r"(?i)(?:(?<n>a)|(?<n>b))\k<n>");
    assert!(regex.is_match("aA").unwrap());
    assert!(regex.is_match("bB").unwrap());
}

#[test]
fn conditional_on_duplicate_group_name() {
    // The condition holds if any group with the name participated.
    let regex = common::regex(r"(?:(?<n>a)|(?<n>b))(?(<n>)c|d)");
    assert!(regex.is_match("ac").unwrap());
    assert!(regex.is_match("bc").unwrap());
    assert!(!regex.is_match("ad").unwrap());

    let regex = common::regex(r"(?<n>a)?(?(<n>)b|c)");
    assert!(regex.is_match("ab").unwrap());
    assert!(regex.is_match("c").unwrap());
}

#[test]
fn capture_names_with_zero_repetition() {
    // A named capture group inside a {0} quantifier is never matched, but
    // it still counts as a capture group for numbering purposes. The
    // capture_names API must report the correct count and index-to-name
    // mapping.
    let regex = common::regex(r"(?<foo>x){0}(?<bar>y)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(capture_names, vec![None, Some("foo"), Some("bar")]);
    assert_eq!(regex.captures_len(), 3);

    // Multiple zero-repetition groups followed by normal groups
    let regex = common::regex(r"(?<a>x){0}(?<b>y){0}(?<c>z)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(capture_names, vec![None, Some("a"), Some("b"), Some("c")]);
    assert_eq!(regex.captures_len(), 4);

    // {0,0} form should behave the same as {0}
    let regex = common::regex(r"(?<foo>x){0,0}(?<bar>y)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(capture_names, vec![None, Some("foo"), Some("bar")]);

    // non-named groups mixed with named groups
    let regex = common::regex(r"(a)(?<foo>x){0}(b)(?<bar>y)(c)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(
        capture_names,
        vec![None, None, Some("foo"), None, Some("bar"), None]
    );

    // Alternations, nested groups etc.
    let regex = common::regex(r"(?<a>x|y){0}(?<b>z){0}(?<c>z(?<d>foo){0})|(?<e>bar)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(
        capture_names,
        vec![None, Some("a"), Some("b"), Some("c"), Some("d"), Some("e")]
    );
    assert_eq!(regex.captures_len(), 6);

    // Backrefs, subroutine calls etc.
    let regex = common::regex(r"(?<a>x|y){0}(?<b>z\g<a>){0}(?<c>z(?<d>foo){0})|(?<e>bar)\n<e>");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(
        capture_names,
        vec![None, Some("a"), Some("b"), Some("c"), Some("d"), Some("e")]
    );
    assert_eq!(regex.captures_len(), 6);

    // trailing positive lookahead
    let regex = common::regex(
        r"(example)(?<a>x|y){0}(?=(?<b>z)(foo)(?<bar>hello)(?:not-a-capture-group))(test)",
    );
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(
        capture_names,
        vec![None, None, Some("a"), Some("b"), None, Some("bar"), None]
    );
    assert_eq!(regex.captures_len(), 7);

    // define groups
    let regex = common::regex(r"(?(DEFINE)(a)(?<b>b))\g<b>(?<c>c)(d)");
    let capture_names = regex.capture_names().collect::<Vec<_>>();
    assert_eq!(capture_names, vec![None, None, Some("b"), Some("c"), None]);
    assert_eq!(regex.captures_len(), 5);
}

#[test]
fn captures_zero_repetition_group_count() {
    // Verify that captures_len correctly counts groups inside {0} quantifiers
    // in both str and bytes modes (the common::assert_captures helper checks both)
    let captures = common::assert_captures(r"(?<a>x){0}(?<b>y)(?<c>z)", "xyz").unwrap();
    assert_eq!(captures.len(), 4);
    assert_eq!(captures.name("a").map(|m| m.as_str()), None);
    assert_eq!(captures.name("b").map(|m| m.as_str()), Some("y"));
    assert_eq!(captures.name("c").map(|m| m.as_str()), Some("z"));
}

#[test]
fn captures_fancy() {
    let captures = common::assert_captures(r"\s*(\w+)(?=\.)", "foo bar.").unwrap();
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), " bar", 3, 7);
    assert_match(captures.get(1), "bar", 4, 7);
    assert!(captures.get(2).is_none());
}

#[test]
fn nested_repeats_preserve_capture_numbering() {
    let re = RegexBuilder::new(r"(x+){1,}(y)$")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let captures = re.captures("xxxy").unwrap().unwrap();
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(1), "xxx", 0, 3);
    assert_match(captures.get(2), "y", 3, 4);
}

#[test]
fn optional_group_repeated_captures_last_iteration() {
    // The group can match at most one character, so it can never capture "bb".
    let captures = common::assert_captures(r"(b?)+", "bb").unwrap();
    assert_match(captures.get(0), "bb", 0, 2);
    assert_match(captures.get(1), "b", 1, 2);

    // Same pattern with a lookahead, so it runs on the VM instead of being delegated.
    let captures = common::assert_captures(r"(b?){1,}(?=c)", "bbc").unwrap();
    assert_match(captures.get(0), "bb", 0, 2);
    assert_match(captures.get(1), "b", 1, 2);

    let captures = common::assert_captures(r"(?<x>[ab]?)+", "ab").unwrap();
    assert_match(captures.get(1), "b", 1, 2);
}

#[test]
fn concat_repeats_preserve_capture_slots() {
    for pattern in [
        r"(a)*b?(a)+",
        r"(a)*b?(a)+(?!c)",
        r"(a)+b?(a)+(?!c)",
        r"(a){1,2}b?(a){1,2}",
    ] {
        let captures = common::assert_captures(pattern, "aa").unwrap();
        assert_eq!(captures.len(), 3, "{pattern}");
        assert_match(captures.get(1), "a", 0, 1);
        assert_match(captures.get(2), "a", 1, 2);
    }

    let captures = common::assert_captures(r"(?:x(a))*b?(?:x(a))+", "xaxa").unwrap();
    assert_match(captures.get(1), "a", 1, 2);
    assert_match(captures.get(2), "a", 3, 4);
}

#[test]
fn concat_repeats_preserve_skipped_middle_capture() {
    let captures = common::assert_captures(r"a*(a)?a+", "aa").unwrap();
    assert!(captures.get(1).is_none());
}

#[test]
fn backref_to_group_in_nested_repeat_sees_last_iteration() {
    let captures = common::assert_captures(r"(a+)+\1", "aaaa").unwrap();
    assert_match(captures.get(0), "aaaa", 0, 4);
    assert_match(captures.get(1), "a", 2, 3);

    let captures = common::assert_captures(r"(a?)+\1", "a").unwrap();
    assert_match(captures.get(0), "a", 0, 1);
    assert_match(captures.get(1), "", 1, 1);

    let captures = common::assert_captures(r"(\w+)+\1", "abcbc").unwrap();
    assert_match(captures.get(0), "abcbc", 0, 5);
    assert_match(captures.get(1), "bc", 1, 3);

    let captures = common::assert_captures(r"^(?:(\d+)+,)\1$", "12,2").unwrap();
    assert_match(captures.get(0), "12,2", 0, 4);
    assert_match(captures.get(1), "2", 1, 2);

    let captures = common::assert_captures(r"((a)?)+\2", "aa").unwrap();
    assert_match(captures.get(0), "aa", 0, 2);
    assert_match(captures.get(1), "", 1, 1);
    assert_match(captures.get(2), "a", 0, 1);

    // A backreference to another group doesn't keep the nested repeat around group 1
    let text = format!("{}c", "a".repeat(40));
    assert!(common::assert_captures(r"^(a+)+(b)\2$", &text).is_none());
}

#[test]
fn conditional_on_group_in_nested_repeat_sees_previous_iteration() {
    // The first iteration of group 1 takes the `b` branch; later ones see it set and take `a`.
    let captures = common::assert_captures(r"((?(1)a|b)+)+", "baab").unwrap();
    assert_match(captures.get(0), "baa", 0, 3);
    assert_match(captures.get(1), "aa", 1, 3);

    let captures = common::assert_captures(r"((?(1)a|b)+)*c", "baac").unwrap();
    assert_match(captures.get(0), "baac", 0, 4);
    assert_match(captures.get(1), "aa", 1, 3);
}

#[test]
fn backref_inside_own_group_reads_previous_capture() {
    let captures = common::assert_captures(r"(?:(\1|a)b){2}", "abab").unwrap();
    assert_match(captures.get(0), "abab", 0, 4);
    assert_match(captures.get(1), "a", 2, 3);

    let captures = common::assert_captures(r"^(a|\1b)+$", "aab").unwrap();
    assert_match(captures.get(1), "ab", 1, 3);

    let captures = common::assert_captures(r"^((?(1)b|a))+$", "ab").unwrap();
    assert_match(captures.get(1), "b", 1, 2);
    assert!(common::assert_captures(r"^((?(1)b|a))$", "b").is_none());

    let captures = common::assert_captures(r"^(?:(?=(\1?a))a)+$", "aaa").unwrap();
    assert_match(captures.get(1), "a", 2, 3);

    let captures = common::assert_captures(r"(?i)^(?<n>a|\k<n>b)+$", "aAB").unwrap();
    assert_match(captures.get(1), "AB", 1, 3);

    assert!(common::assert_captures(r"^(?:(a|b\g<2>)(c\1))+$", "acabcaca").is_none());
}

#[test]
fn captures_fancy_named() {
    let captures = common::assert_captures(r"\s*(?<name>\w+)(?=\.)", "foo bar.").unwrap();
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), " bar", 3, 7);
    assert_match(captures.name("name"), "bar", 4, 7);
    assert_eq!(captures.index(0), " bar");
    assert_eq!(captures.index("name"), "bar");
    assert!(captures.get(2).is_none());
}

#[test]
fn captures_fancy_unmatched_group() {
    let captures = common::assert_captures(r"(\w+)(?=\.)|(\w+)(?=!)", "foo! bar.").unwrap();
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "foo", 0, 3);
    assert!(captures.get(1).is_none());
    assert_match(captures.get(2), "foo", 0, 3);
}

#[test]
fn optional_capture_group_unmatched_is_none() {
    let captures = common::assert_captures(r"(\w+)?@(\w+).", "@host.").unwrap();
    assert!(captures.get(1).is_none());
    assert_match(captures.get(2), "host", 1, 5);
}

#[test]
fn optional_capture_group_matched_is_some() {
    let captures = common::assert_captures(r"(\w+)?@(\w+).", "user@host.").unwrap();
    assert_match(captures.get(1), "user", 0, 4);
    assert_match(captures.get(2), "host", 5, 9);
}

#[test]
fn class_seq_optional_capture_backtracks() {
    // The leading lookahead routes the easy suffix through the VM, where it is
    // handled by ClassSeq. The greedy optional must give its `a` back so
    // the following literal can match, and its capture must be rolled back.
    let captures = common::assert_captures(r"(?=a)(a)?a", "a").unwrap();
    assert!(captures.get(1).is_none());

    let captures = common::assert_captures(r"(?=a)(a)??a", "a").unwrap();
    assert!(captures.get(1).is_none());

    let captures = common::assert_captures(r"(?=a)(a)?a", "aa").unwrap();
    assert_eq!(captures.get(1).unwrap().as_str(), "a");
}

#[test]
fn class_seq_preserves_lazy_class_repetitions() {
    // The lookahead delegates its easy body to ClassSeq while the
    // backreference makes the captured endpoint observable. A trailing lazy
    // repeat must remain lazy.
    let captures = common::assert_captures(r"(?=(\s*?))\1", "   ").unwrap();
    assert_eq!(captures.get(0).unwrap().as_str(), "");
    assert_eq!(captures.get(1).unwrap().as_str(), "");
}

#[test]
fn captures_after_lookbehind() {
    let captures = captures(
        r"\s*(?<=[() ])(@\w+)(\([^)]*\))?\s*",
        " @another(foo bar)   ",
    );
    assert_match(captures.get(1), "@another", 1, 9);
    assert_match(captures.get(2), "(foo bar)", 9, 18);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn non_empty_captures_inside_variable_lookbehind() {
    let captures = captures(r"(?<=(a+)(b+))x", "aaabbbx");
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "x", 6, 7);
    assert_match(captures.get(1), "aaa", 0, 3);
    assert_match(captures.get(2), "bbb", 3, 6);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn empty_capture_inside_variable_lookbehind() {
    let captures = captures(r"(?<=(a+)(b*))c", "aaac");
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "c", 3, 4);
    assert_match(captures.get(1), "aaa", 0, 3);
    // Empty match for b* since there are no b's
    assert_match(captures.get(2), "", 3, 3);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn named_captures_inside_variable_lookbehind() {
    let captures = captures(r"(?<=(?<first>a+)(?<second>b+))x", "aaabbbx");
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "x", 6, 7);
    assert_match(captures.name("first"), "aaa", 0, 3);
    assert_match(captures.name("second"), "bbb", 3, 6);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn captures_both_inside_and_outside_variable_lookbehind() {
    let captures = captures(r"(?<=(a+)(b+))(c+)(d+)", "aaabbbcccddd");
    assert_eq!(captures.len(), 5);
    assert_match(captures.get(0), "cccddd", 6, 12);
    assert_match(captures.get(1), "aaa", 0, 3);
    assert_match(captures.get(2), "bbb", 3, 6);
    assert_match(captures.get(3), "ccc", 6, 9);
    assert_match(captures.get(4), "ddd", 9, 12);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn captures_inside_variable_lookbehind_alternation() {
    let captures = captures(r"(?<=(a)|(ab))x", "abx");
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "x", 2, 3);
    assert!(captures.get(1).is_none());
    assert_match(captures.get(2), "ab", 0, 2);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn captures_inside_variable_lookbehind_many_candidates() {
    // With many candidate start positions (a+ in a long string), the engine
    // must still find the correct rightmost match rather than stopping early
    // or returning a wrong result. Capture group 1 should hold a single `a`
    // at the rightmost candidate start, confirming the right candidate was
    // picked rather than a longer run.
    let haystack = "a".repeat(100) + "x";
    let captures = captures(r"(?<=(?!^)(a+)\1)x", &haystack);
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "x", haystack.len() - 1, haystack.len());
    assert_match(captures.get(1), "a", haystack.len() - 3, haystack.len() - 2);
}

#[test]
fn captures_with_keepout_inside_at_end() {
    let captures = captures(r"\s*(\w+\K)(?=\.)", "foo bar.");
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "", 7, 7);
    assert_match(captures.get(1), "bar", 4, 7);
    assert!(captures.get(2).is_none());
}

#[test]
fn captures_with_keepout_inside_in_middle() {
    let captures = captures(r"\s*(b\Kar)(?=\.)", "foo bar.");
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "ar", 5, 7);
    assert_match(captures.get(1), "bar", 4, 7);
    assert!(captures.get(2).is_none());
}

#[test]
fn captures_with_keepout_between() {
    let captures = captures(r"(\w+)\K\s*(\w+)(?=\.)", "foo bar.");
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), " bar", 3, 7);
    assert_match(captures.get(1), "foo", 0, 3);
    assert_match(captures.get(2), "bar", 4, 7);
    assert!(captures.get(3).is_none());
}

#[test]
fn captures_with_nested_keepout() {
    let captures = captures(r"(\w\K)+\s*(\w+)(?=\.)", "foo bar.");
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), " bar", 3, 7);
    assert_match(captures.get(1), "o", 2, 3);
    assert_match(captures.get(2), "bar", 4, 7);
    assert!(captures.get(3).is_none());
}

#[test]
fn conditional_backtracks_into_alternative_without_group() {
    // The first alternative sets group 1, so the condition holds, but then the true branch
    // doesn't match. The second alternative matches the same text without setting the group.
    for (pattern, text) in [
        (r"(?:(b)|b)(?(1)c|a)", "ba"),
        (r"(?:(b)|\w)(?(1)c|a)", "ba"),
        (r"(?:a(b)|(a)b)(?(1)c|a)", "aba"),
        (r"(?:(?<quote>')|')(?(<quote>)c|a)", "'a"),
        (r"(?>(?:(b)|b)(?(1)c|a))", "ba"),
    ] {
        let captures = common::regex(pattern).captures(text).unwrap();
        let captures = captures.unwrap_or_else(|| panic!("{pattern} should match {text}"));
        assert_eq!(captures.get(0).unwrap().as_str(), text, "{pattern}");
        assert!(captures.get(1).is_none(), "{pattern}");
    }
}

#[test]
fn captures_with_conditional() {
    let captures = captures(r"^(?((ab))c|d)$", "abc");
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "abc", 0, 3);
    assert_match(captures.get(1), "ab", 0, 2);
    assert!(captures.get(2).is_none());
}

#[test]
fn capture_with_crlf_flag() {
    // The following test cases are adopted from the test cases of the `regex-automata` crate:
    // https://github.com/rust-lang/regex/blob/c79c40a39ebc4ffdc9b886e34806b9085583b769/testdata/crlf.toml
    assert_capture_with_crlf_flag(
        r"(?mR)^[a-z]+$",
        "abc\r\ndef\r\nxyz",
        vec!["abc", "def", "xyz"],
        vec![(0..3), (5..8), (10..13)],
    );
    assert_capture_with_crlf_flag(r"(?mR)^$", "abc\r\ndef\r\nxyz", vec![], vec![]);
    assert_capture_with_crlf_flag(r"(?mR)^$", "", vec![""], vec![(0..0)]);
    assert_capture_with_crlf_flag(r"(?mR)^$", "\r\n", vec!["", ""], vec![(0..0), (2..2)]);
    assert_capture_with_crlf_flag(
        r"(?mR)^",
        "abc\r\ndef\r\nxyz",
        vec!["", "", ""],
        vec![(0..0), (5..5), (10..10)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)^",
        "\r\n\r\n\r\n",
        vec!["", "", "", ""],
        vec![(0..0), (2..2), (4..4), (6..6)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)^",
        "\r\r\r",
        vec!["", "", "", ""],
        vec![(0..0), (1..1), (2..2), (3..3)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)^",
        "\n\n\n",
        vec!["", "", "", ""],
        vec![(0..0), (1..1), (2..2), (3..3)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)$",
        "abc\r\ndef\r\nxyz",
        vec!["", "", ""],
        vec![(3..3), (8..8), (13..13)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)$",
        "\r\n\r\n\r\n",
        vec!["", "", "", ""],
        vec![(0..0), (2..2), (4..4), (6..6)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)$",
        "\r\r\r",
        vec!["", "", "", ""],
        vec![(0..0), (1..1), (2..2), (3..3)],
    );
    assert_capture_with_crlf_flag(
        r"(?mR)$",
        "\n\n\n",
        vec!["", "", "", ""],
        vec![(0..0), (1..1), (2..2), (3..3)],
    );
    // In CRLF mode, `.` should not match `\r` or `\n`
    assert_capture_with_crlf_flag(r"(?R).", "\r\n\r\n\r\n", vec![], vec![]);
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_capture_with_crlf_flag(
    regex_src: &str,
    text: &str,
    expected_texts: Vec<&str>,
    expected_spans: Vec<Range<usize>>,
) {
    fn assert_capture_matches(
        regex_src: &str,
        text: &str,
        expected_texts: &[&str],
        expected_spans: &[Range<usize>],
    ) {
        let regex = common::regex(regex_src);
        let capture_matches: Vec<_> = regex.captures_iter(text).map(|c| c.unwrap()).collect();
        assert_eq!(
            capture_matches.len(),
            expected_texts.len(),
            "Pattern '{}' on '{}': expected {} matches, got {}",
            regex_src,
            text.escape_default(),
            expected_texts.len(),
            capture_matches.len(),
        );
        for (captures, (&expected_text, expected_span)) in capture_matches
            .iter()
            .zip(expected_texts.iter().zip(expected_spans.iter()))
        {
            assert_match(
                captures.get(0),
                expected_text,
                expected_span.start,
                expected_span.end,
            );
        }
    }

    fn make_harder(regex_src: &str) -> String {
        // Wrap the original regex source in an atomic group to make it `hard` so that the execution of the regex is
        // handled by the backtracking VM engine implemented in `fancy-regex` rather than delegated to the engine of
        // `regex-automata`.
        format!(r"(?>{})", regex_src)
    }

    // Verify that the regex-automata's engine is able to handle the CRLF flag.
    assert_capture_matches(regex_src, text, &expected_texts, &expected_spans);

    // Verify that the fancy-regex's backtracking VM engine is able to handle the CRLF flag.
    assert_capture_matches(
        make_harder(regex_src).as_str(),
        text,
        &expected_texts,
        &expected_spans,
    );
}

#[test]
fn captures_iter() {
    let text = "11 21 33";

    let all_captures = common::assert_captures_iter(r"(?P<num>\d)\d", text);
    assert_eq!(all_captures.len(), 3);

    assert_eq!(all_captures[0].len(), 2);
    assert_match(all_captures[0].get(0), "11", 0, 2);
    assert_match(all_captures[0].name("num"), "1", 0, 1);

    assert_eq!(all_captures[1].len(), 2);
    assert_match(all_captures[1].get(0), "21", 3, 5);
    assert_match(all_captures[1].name("num"), "2", 3, 4);

    assert_eq!(all_captures[2].len(), 2);
    assert_match(all_captures[2].get(0), "33", 6, 8);
    assert_match(all_captures[2].name("num"), "3", 6, 7);
}

#[test]
fn captures_iter_attributes() {
    let text = "11 21 33";
    let regex = common::regex(r"(?P<num>\d)\d");

    let all_captures = regex.captures_iter(text);

    assert_eq!(all_captures.text(), text);
    assert_eq!(regex.as_str(), all_captures.regex().as_str());
}

#[test]
fn captures_iter_continue_from_previous_match_end() {
    let text = "1122 33";

    let all_caps = common::assert_captures_iter(r"\G(\d)\d", text);
    assert_eq!(all_caps.len(), 2);
    assert_eq!(all_caps[0].get(0).unwrap().start(), 0);
    assert_eq!(all_caps[0].get(0).unwrap().end(), 2);
    assert_eq!(all_caps[0].get(1).unwrap().start(), 0);
    assert_eq!(all_caps[0].get(1).unwrap().end(), 1);
    assert_eq!(all_caps[1].get(0).unwrap().start(), 2);
    assert_eq!(all_caps[1].get(0).unwrap().end(), 4);
    assert_eq!(all_caps[1].get(1).unwrap().start(), 2);
    assert_eq!(all_caps[1].get(1).unwrap().end(), 3);
}

#[test]
fn captures_iter_continue_from_previous_match_end_with_zero_width_match() {
    let text = "1122 33";

    for (i, caps) in common::regex(r"\G\d*").captures_iter(text).enumerate() {
        let caps = caps.unwrap();

        match i {
            0 => {
                assert_eq!(caps.get(0).unwrap().start(), 0);
                assert_eq!(caps.get(0).unwrap().end(), 4);
            }
            i => panic!("Expected 1 result, got {}", i + 1),
        }
    }
}

#[test]
fn captures_iter_continue_from_previous_match_end_single_match() {
    let text = "123 456 789";

    for (i, caps) in common::regex(r"\G(\d+)").captures_iter(text).enumerate() {
        let caps = caps.unwrap();

        match i {
            0 => {
                assert_eq!(caps.get(0).unwrap().start(), 0);
                assert_eq!(caps.get(0).unwrap().end(), 3);
                assert_eq!(caps.get(1).unwrap().start(), 0);
                assert_eq!(caps.get(1).unwrap().end(), 3);
            }
            i => panic!("Expected 1 result, got {}", i + 1),
        }
    }
}

#[test]
fn captures_iter_continue_from_previous_match_end_with_keepout() {
    // \G..\K(?=(.)) — \K resets the match start to after two consumed bytes, producing
    // zero-length group 0 matches. Iteration must not stop after the first match because
    // the VM actually consumed real bytes before \K fired, so \G should keep succeeding.
    let text = "aabbcc";

    // Each match: group 0 is zero-length at the position after the two consumed chars,
    // group 1 captures the next single char via the lookahead.
    for (i, caps) in common::regex(r"\G..\K(?=(.))")
        .captures_iter(text)
        .enumerate()
    {
        let caps = caps.unwrap();

        match i {
            0 => {
                assert_eq!(caps.get(0).unwrap().start(), 2);
                assert_eq!(caps.get(0).unwrap().end(), 2);
                assert_eq!(caps.get(1).unwrap().start(), 2);
                assert_eq!(caps.get(1).unwrap().end(), 3);
            }
            1 => {
                assert_eq!(caps.get(0).unwrap().start(), 5);
                assert_eq!(caps.get(0).unwrap().end(), 5);
                assert_eq!(caps.get(1).unwrap().start(), 5);
                assert_eq!(caps.get(1).unwrap().end(), 6);
            }
            i => panic!("Expected 2 results, got {}", i + 1),
        }
    }
}

#[test]
fn captures_from_pos() {
    let text = "11 21 33";

    let captures = common::assert_captures_from_pos(r"(\d)\d", text, 3).unwrap();
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "21", 3, 5);
    assert_match(captures.get(1), "2", 3, 4);
    let matches: Vec<_> = captures.iter().collect();
    assert_eq!(matches.len(), 2);
    assert_match(matches[0], "21", 3, 5);
    assert_match(matches[1], "2", 3, 4);

    let captures = common::assert_captures_from_pos(r"(\d+)\1", text, 3).unwrap();
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "33", 6, 8);
    assert_match(captures.get(1), "3", 6, 7);
    let matches: Vec<_> = captures.iter().collect();
    assert_eq!(matches.len(), 2);
    assert_match(matches[0], "33", 6, 8);
    assert_match(matches[1], "3", 6, 7);

    let captures = common::assert_captures_from_pos(r"(?P<foo>\d+)\k<foo>", text, 3).unwrap();
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "33", 6, 8);
    assert_match(captures.name("foo"), "3", 6, 7);
    let matches: Vec<_> = captures.iter().collect();
    assert_eq!(matches.len(), 2);
    assert_match(matches[0], "33", 6, 8);
    assert_match(matches[1], "3", 6, 7);

    let captures = common::assert_captures_from_pos(r"(?P<foo>\d+)(?P=foo)", text, 3).unwrap();
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "33", 6, 8);
    assert_match(captures.name("foo"), "3", 6, 7);
    let matches: Vec<_> = captures.iter().collect();
    assert_eq!(matches.len(), 2);
    assert_match(matches[0], "33", 6, 8);
    assert_match(matches[1], "3", 6, 7);
}

#[test]
fn captures_from_pos_past_end_wrap() {
    let re = fancy_regex::RegexBuilder::new(r"^(<{7})(?:\s+(\S.*?))?$\n?")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.captures_from_pos("ab", 12);
    assert_matches!(result, Ok(None));
}

#[test]
fn captures_from_pos_past_end_fancy() {
    let re = fancy_regex::RegexBuilder::new(r"(?<=a)b")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.captures_from_pos("ab", 12);
    assert_matches!(result, Ok(None));
}

#[test]
fn captures_from_pos_at_end_still_runs() {
    let re = fancy_regex::RegexBuilder::new("$")
        .oniguruma_mode(true)
        .build()
        .unwrap();
    let result = re.captures_from_pos("ab", 2).unwrap();
    assert!(result.is_some(), "pattern `$` must match at end-of-text");
}

#[test]
fn captures_from_pos_looking_left() {
    let regex = common::regex(r"\b(\w)");

    // This should *not* match because `\b` doesn't match between a and x
    let result = regex.captures_from_pos("ax", 1).unwrap();
    assert!(result.is_none());

    let captures = assert_captures(regex.captures_from_pos(".x", 1));
    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "x", 1, 2);
    assert_match(captures.get(1), "x", 1, 2);
}

#[test]
fn captures_input_wrap_range_keeps_anchor_context() {
    assert!(common::assert_captures_input(r"\bat\b", "batter", 0, 1..3).is_none());

    let captures = common::assert_captures_input(r"(?m)^foo$", "xx\nfoo\nzz", 0, 3..6).unwrap();
    assert_match(captures.get(0), "foo", 3, 6);
}

#[test]
fn captures_input_fancy_range_allows_lookaround_outside_range() {
    let captures = common::assert_captures_input(r"(?=(foo))\1(?=bar)", "foobar", 0, 0..3).unwrap();
    assert_match(captures.get(0), "foo", 0, 3);
    assert_match(captures.get(1), "foo", 0, 3);

    let captures = common::assert_captures_input(r"(?<=foo)(bar)", "foobar", 3, 3..6).unwrap();
    assert_match(captures.get(0), "bar", 3, 6);
    assert_match(captures.get(1), "bar", 3, 6);
}

#[test]
fn captures_input_text_boundary_overrides() {
    let re = RegexBuilder::new(r"\A(foo)\z")
        .allow_input_assertion_overrides(true)
        .build()
        .unwrap();
    let re_bytes = RegexBuilder::new(r"\A(foo)\z")
        .bytes_mode(BytesMode::Ascii)
        .allow_input_assertion_overrides(true)
        .build()
        .unwrap();
    let caps = re
        .captures_input(RegexInput::new("foo").start_text(false).end_text(false))
        .unwrap();
    assert!(caps.is_none());
    let caps = re_bytes
        .captures_input(
            RegexInput::new("foo".as_bytes())
                .start_text(false)
                .end_text(false),
        )
        .unwrap();
    assert!(caps.is_none());

    let caps = re
        .captures_input(RegexInput::new("foo").start_text(true).end_text(true))
        .unwrap()
        .unwrap();
    assert_match(caps.get(0), "foo", 0, 3);
    assert_match(caps.get(1), "foo", 0, 3);

    let caps = re_bytes
        .captures_input(
            RegexInput::new("foo".as_bytes())
                .start_text(true)
                .end_text(true),
        )
        .unwrap()
        .unwrap();
    assert_eq!(caps.get(0).map(|m| (m.start(), m.end())), Some((0, 3)));
    assert_eq!(caps.get(1).map(|m| (m.start(), m.end())), Some((0, 3)));
}

#[test]
fn captures_iter_input_respects_range_for_empty_matches() {
    let regex = common::regex(r"(?m)(^)");
    let text = "a\nb\n";
    let spans: Vec<_> = regex
        .captures_iter_input(RegexInput::new(text).range(2..4))
        .map(|caps| {
            let caps = caps.unwrap();
            let m = caps.get(0).unwrap();
            (m.start(), m.end())
        })
        .collect();
    assert_eq!(spans, vec![(2, 2), (4, 4)]);
}

#[test]
fn captures_iter_collect_when_backtrack_limit_hit() {
    use fancy_regex::{BytesMode, RegexBuilder};
    let r = RegexBuilder::new("(x+x+)+(?>y)")
        .backtrack_limit(1)
        .build()
        .unwrap();
    let result: Vec<_> = r.captures_iter("xxxxxxxxxxy").collect();
    println!("{:?}", result);
    assert_eq!(result.len(), 1);
    assert!(result[0].is_err());

    // The same behaviour must hold in bytes mode.
    let r = RegexBuilder::new("(x+x+)+(?>y)")
        .bytes_mode(BytesMode::Ascii)
        .backtrack_limit(1)
        .build()
        .unwrap();
    let result: Vec<_> = r.captures_iter(b"xxxxxxxxxxy").collect();
    assert_eq!(result.len(), 1);
    assert!(result[0].is_err());
}

#[test]
fn captures_in_lookbehind_subroutine_call() {
    let captures = captures(r"(?<=(?<A>.)\g<A>)b", "axyabc");

    assert_eq!(captures.len(), 2);
    assert_match(captures.get(0), "b", 4, 5);

    // right most capture takes precedence
    assert_match(captures.get(1), "a", 3, 4);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn captures_in_variable_lookbehind_subroutine_call() {
    let regex = common::regex(r"(?<=(?<A>[^b])(?<B>b+)\g<A>)d");

    let captures = assert_captures(regex.captures_from_pos("aaabbcd", 5));
    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "d", 6, 7);
    assert_match(captures.get(2), "bb", 3, 5);

    // right most capture takes precedence
    assert_match(captures.get(1), "c", 5, 6);
}

#[test]
fn self_recursive_capture_groups() {
    // Test recursive pattern with capture groups
    let caps1 = captures(r"(?<foo>a|\(\g<foo>\))", "((((((a))))))");

    // According to Oniguruma behavior, capture group 1 should match the same as group 0
    // for the input "((((((a))))))"
    assert_eq!(caps1.len(), 2);
    assert_match(caps1.get(0), "((((((a))))))", 0, 13);
    assert_match(caps1.get(1), "((((((a))))))", 0, 13);

    // Test with simpler input "(a)"
    let caps2 = captures(r"(?<foo>a|\(\g<foo>\))", "(a)");
    assert_eq!(caps2.len(), 2);
    assert_match(caps2.get(0), "(a)", 0, 3);
    assert_match(caps2.get(1), "(a)", 0, 3);
}

#[test]
fn recursive_call_backtracks_into_a_returned_capture() {
    let caps = captures(r"^(?<c>(?<leaf>a|aa)|\(\g<c>\)|\[\g<c>\])$", "([aa])");
    assert_match(caps.name("c"), "([aa])", 0, 6);
    assert_match(caps.name("leaf"), "aa", 2, 4);
}

#[test]
fn forward_reference_subroutine_capture_groups() {
    // Test that a subroutine call updates the capture group
    let captures = captures(r"\g<_B>\g<_B>|\zEND(?<_A>.a.)(?<_B>.b.)", "xbxyby");

    assert_eq!(captures.len(), 3);
    assert_match(captures.get(0), "xbxyby", 0, 6);
    assert!(captures.name("_A").is_none());
    assert_match(captures.name("_B"), "yby", 3, 6);
}

#[test]
fn lookbehind_subroutine_reentry_does_not_panic() {
    let regex = common::regex(r"aa(a)(?<=\g<1>aa)\1");
    assert!(regex.captures("aaa").unwrap().is_none());

    let caps = assert_captures(regex.captures("aaaa"));
    assert_eq!(caps.len(), 2);
    assert_match(caps.get(0), "aaaa", 0, 4);
    assert_match(caps.get(1), "a", 0, 1);
}

#[test]
fn repeated_recursive_subroutine_capture_groups() {
    let regex = common::regex(r"(a\g<1>?b)+");
    let caps = assert_captures(regex.captures("abaabb"));
    assert_eq!(caps.len(), 2);
    assert_match(caps.get(0), "abaabb", 0, 6);
    assert_match(caps.get(1), "aabb", 2, 6);
}

#[test]
#[cfg(feature = "variable-lookbehinds")]
fn variable_lookbehind_captures_followed_by_earlier_assertion() {
    let caps = captures(r"(?<=x(?=b)(b+))c", "xbbbc");
    assert_eq!(caps.len(), 2);
    assert_match(caps.get(0), "c", 4, 5);
    assert_match(caps.get(1), "bbb", 1, 4);

    let caps2 = captures(r"(?<=a+(?=b)(b))c", "aaabc");
    assert_eq!(caps2.len(), 2);
    assert_match(caps2.get(0), "c", 4, 5);
    assert_match(caps2.get(1), "b", 3, 4);
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn variable_lookbehind_captures_end_at_the_lookbehind_end() {
    // `a` alone doesn't reach the `x`
    let caps = captures(r"(?<=(a|ab))x", "abx");
    assert_match(caps.get(1), "ab", 0, 2);

    let caps = captures(r"(?<=(a|ab)(c|bcd)?)x", "abcdx");
    assert_match(caps.get(1), "a", 0, 1);
    assert_match(caps.get(2), "bcd", 1, 4);

    let caps = captures(r"(?<=(\w+?))x", "abx");
    assert_match(caps.get(1), "b", 1, 2);
}

#[test]
fn recursive_group_captures_its_outermost_run() {
    for (pattern, text, expected) in [
        (r"(\((?:[^()]|\g<1>)*\))", "x(a(b)c(d)e)", (1, 12)),
        (r"(?<p>\((?:x|\g<p>)*\))", "((x)(x))", (0, 8)),
        (r"(a\g<1>?\g<1>?b)", "aababb", (0, 6)),
        // Through another group, and through the whole pattern
        (r"(a\g<2>*)(b\g<1>?c){0}", "abacbc", (0, 6)),
        (r"(\((?:x|\g<0>)*\))", "((x)(x))", (0, 8)),
        // The backref reads the group after it has ended
        (r"(\((?:x|\g<1>)*\))\1", "(()())(()())", (0, 6)),
    ] {
        let regex = common::regex(pattern);
        let caps = assert_captures(regex.captures(text));
        let group = caps.get(1).unwrap();
        assert_eq!((group.start(), group.end()), expected, "{pattern}");
    }
}

#[test]
fn recursive_group_reads_its_last_completed_capture() {
    // The condition is checked while the outer run of group 1 is still open, after
    // the inner one captured `a`
    let regex = common::regex(r"(a|b\g<1>(?(1)c|d))");
    let caps = assert_captures(regex.captures("bac"));
    assert_match(caps.get(1), "bac", 0, 3);

    // This used to panic, because the inner run left the group with a start after its end
    let regex = common::regex(r"(\w(?=\1*\g<1>*))");
    let caps = assert_captures(regex.captures("bcaa"));
    assert_match(caps.get(1), "b", 0, 1);
}

#[test]
fn captures_easy() {
    let caps = common::assert_captures(r"(\d+)-(\d+)", "abc 123-456 def").unwrap();
    assert_eq!(caps.len(), 3);
    assert_match(caps.get(0), "123-456", 4, 11);
    assert_match(caps.get(1), "123", 4, 7);
    assert_match(caps.get(2), "456", 8, 11);
    assert!(caps.get(3).is_none());
}

#[test]
fn captures_named() {
    let caps = common::assert_captures(r"(?<first>\d+)-(?<second>\d+)", "12-34").unwrap();
    assert_match(caps.name("first"), "12", 0, 2);
    assert_match(caps.name("second"), "34", 3, 5);
    assert!(caps.name("nonexistent").is_none());
}

#[test]
fn captures_iter_groups() {
    let caps = common::assert_captures(r"(\d+)-(\d+)", "123-456").unwrap();
    let groups: Vec<_> = caps.iter().collect();
    assert_eq!(groups.len(), 3);
    assert_match(groups[0], "123-456", 0, 7);
    assert_match(groups[1], "123", 0, 3);
    assert_match(groups[2], "456", 4, 7);
}

#[test]
fn captures_backrefs() {
    let caps = common::assert_captures(r"(\w+)\s+\1", "abc abc").unwrap();
    assert_eq!(caps.len(), 2);
    assert_match(caps.get(0), "abc abc", 0, 7);
    assert_match(caps.get(1), "abc", 0, 3);
}

#[test]
fn captures_subroutine() {
    let caps = common::assert_captures(r"^(?<pair>..)\g<pair>$", "abcd").unwrap();
    assert_eq!(caps.len(), 2);
    assert_match(caps.get(0), "abcd", 0, 4);
    assert_match(caps.name("pair"), "cd", 2, 4);
}

#[test]
fn captures_lookbehind_digits() {
    let caps = common::assert_captures(r"(?<=[a-z])(\d+)", "abc123").unwrap();
    assert_eq!(caps.len(), 2);
    assert_match(caps.get(0), "123", 3, 6);
    assert_match(caps.get(1), "123", 3, 6);
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn captures<'a>(re: &str, text: &'a str) -> Captures<'a, str> {
    let regex = common::regex(re);
    let result = regex.captures(text);
    assert_captures(result)
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_captures(result: Result<Option<Captures<'_, str>>>) -> Captures<'_, str> {
    assert!(
        result.is_ok(),
        "Expected captures to succeed, but was {:?}",
        result
    );
    let captures = result.unwrap();
    assert!(
        captures.is_some(),
        "Expected captures, but was {:?}",
        captures
    );
    captures.unwrap()
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_match(m: Option<Match<'_>>, expected_text: &str, start: usize, end: usize) {
    assert!(m.is_some(), "Expected match, but was {:?}", m);
    let m = m.unwrap();
    assert_eq!(m.as_str(), expected_text);
    assert_eq!(m.start(), start);
    assert_eq!(m.end(), end);
}

#[test]
fn expand() {
    let regex = common::regex("(a)(b)(?<π>c)(?P<x>d)");
    let cap = regex.captures("abcd").unwrap().expect("matched");
    assert_expansion(&cap, "$0", "abcd");
    assert_expansion(&cap, "$1", "a");
    assert_expansion(&cap, "$2", "b");
    assert_expansion(&cap, "$3", "c");
    assert_expansion(&cap, "$4", "d");
    assert_expansion(&cap, "$π", "c");
    assert_expansion(&cap, "$x", "d");
    assert_expansion(&cap, "$0π", "");
    assert_expansion(&cap, "$1π", "");
    assert_expansion(&cap, "$2π", "");
    assert_expansion(&cap, "$3π", "");
    assert_expansion(&cap, "$4π", "");
    assert_expansion(&cap, "$ππ", "");
    assert_expansion(&cap, "$xπ", "");
    assert_expansion(&cap, "${0}π", "abcdπ");
    assert_expansion(&cap, "${1}π", "aπ");
    assert_expansion(&cap, "${2}π", "bπ");
    assert_expansion(&cap, "${3}π", "cπ");
    assert_expansion(&cap, "${4}π", "dπ");
    assert_expansion(&cap, "${π}π", "cπ");
    assert_expansion(&cap, "${x}π", "dπ");
    assert_expansion(&cap, "$", "$");
    assert_expansion(&cap, "$π√", "c√");
    assert_expansion(&cap, "$x√", "d√");
    assert_expansion(&cap, "$$π", "$π");
    assert_expansion(&cap, "${π", "${π");
    assert_python_expansion(&cap, "\\0", "abcd");
    assert_python_expansion(&cap, "\\1", "a");
    assert_python_expansion(&cap, "\\2", "b");
    assert_python_expansion(&cap, "\\3", "c");
    assert_python_expansion(&cap, "\\4", "d");
    assert_python_expansion(&cap, "\\π", "\\π");
    assert_python_expansion(&cap, "\\x", "\\x");
    assert_python_expansion(&cap, "\\0π", "abcdπ");
    assert_python_expansion(&cap, "\\1π", "aπ");
    assert_python_expansion(&cap, "\\2π", "bπ");
    assert_python_expansion(&cap, "\\3π", "cπ");
    assert_python_expansion(&cap, "\\4π", "dπ");
    assert_python_expansion(&cap, "\\ππ", "\\ππ");
    assert_python_expansion(&cap, "\\xπ", "\\xπ");
    assert_python_expansion(&cap, "\\g<0>π", "abcdπ");
    assert_python_expansion(&cap, "\\g<1>π", "aπ");
    assert_python_expansion(&cap, "\\g<2>π", "bπ");
    assert_python_expansion(&cap, "\\g<3>π", "cπ");
    assert_python_expansion(&cap, "\\g<4>π", "dπ");
    assert_python_expansion(&cap, "\\g<π>π", "cπ");
    assert_python_expansion(&cap, "\\g<x>π", "dπ");
    assert_python_expansion(&cap, "\\", "\\");
    assert_python_expansion(&cap, "\\\\π", "\\π");
    assert_python_expansion(&cap, "\\g<π", "\\g<π");
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_expansion(cap: &Captures<'_, str>, replacement: &str, text: &str) {
    let mut buf = "before".to_string();
    cap.expand(replacement, &mut buf);
    assert_eq!(buf, format!("before{}", text));
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_python_expansion(cap: &Captures<'_, str>, replacement: &str, text: &str) {
    assert_eq!(Expander::python().expansion(replacement, cap), text);
}

#[test]
fn expander_escape() {
    match Expander::default().escape("hello") {
        Cow::Borrowed(s) => assert_eq!(s, "hello"),
        _ => panic!("string should be borrowed"),
    }
    assert_eq!(Expander::default().escape("a$b\\c"), "a$$b\\c");
    assert_eq!(Expander::python().escape("a$b\\c"), "a$b\\\\c");
}

#[test]
fn expander_errors() {
    let with_names = common::regex("(?<x>a)");
    let without_names = common::regex("(a)");
    let exp = Expander::default();

    macro_rules! assert_err {
        ($expr:expr, $err:pat) => {
            match $expr {
                Err($err) => {}
                x => panic!("wrong result: {:?}", x),
            }
        };
    }

    // Substitution char at end of template.
    assert_err!(exp.check("$", &with_names), Error::ParseError(_, _));

    // Substitution char not followed by a name or number.
    assert_err!(exp.check("$.", &with_names), Error::ParseError(_, _));

    // Empty delimiter pair.
    assert_err!(exp.check("${}", &with_names), Error::ParseError(_, _));

    // Unterminated delimiter pair.
    assert_err!(exp.check("${", &with_names), Error::ParseError(_, _));

    // Group 0 is always OK.
    assert!(exp.check("$0", &with_names).is_ok());
    assert!(exp.check("$0", &without_names).is_ok());

    // Can't use numbers with named groups.
    assert!(matches!(
        exp.check("$1", &with_names),
        Err(Error::CompileError(ref box_err)) if matches!(**box_err, CompileError::NamedBackrefOnly)
    ));
    assert!(matches!(
        exp.check("${1}", &with_names),
        Err(Error::CompileError(ref box_err)) if matches!(**box_err, CompileError::NamedBackrefOnly)
    ));

    // Unmatched group number.
    assert!(matches!(
        exp.check("$2", &without_names),
        Err(Error::CompileError(ref box_err)) if matches!(**box_err, CompileError::InvalidBackref(2))
    ));
    assert!(matches!(
        exp.check("${2}", &without_names),
        Err(Error::CompileError(ref box_err)) if matches!(**box_err, CompileError::InvalidBackref(2))
    ));

    // Unmatched group name.
    assert!(
        matches!(exp.check("$xx", &with_names), Err(Error::CompileError(ref box_err)) if matches!(**box_err, CompileError::InvalidGroupNameBackref(ref name) if name == "xx")),
    );
    assert!(matches!(
        exp.check("${xx}", &with_names),
        Err(Error::CompileError(ref box_err)) if matches!(**box_err, CompileError::InvalidGroupNameBackref(ref name) if name == "xx")));
}

#[test]
fn absent_repeater_hard_captures_opening_fence() {
    // Matches a markdown code fence where the opening backticks are captured in group 1,
    // then the body is matched while those backticks are absent, then the same backticks close.
    // Pattern: (`{3,})(?~\1)\1  - capture 3+ backticks, absent-repeat until those backticks,
    // then match the same backticks to close.
    let re = common::regex(r"(`{3,})(?~\1)\1");

    // Three-backtick fence
    let cap = re.captures("```code```").unwrap().unwrap();
    assert_match(cap.get(0), "```code```", 0, 10);
    assert_match(cap.get(1), "```", 0, 3);

    // Four-backtick fence - allows backticks inside
    let cap = re.captures("````has ``` inside````").unwrap().unwrap();
    assert_match(cap.get(0), "````has ``` inside````", 0, 22);
    assert_match(cap.get(1), "````", 0, 4);

    // Three backticks should match the shorter fence and stop at the first ``` occurrence
    let cap = re
        .captures("```first``` and ```second```")
        .unwrap()
        .unwrap();
    assert_match(cap.get(0), "```first```", 0, 11);
    assert_match(cap.get(1), "```", 0, 3);
}

#[test]
fn captures_with_unrestricted_group_names() {
    // Hyphenated group name
    let regex = common::regex(r"(?<foo-bar>\w+)");
    let cap = regex.captures("hello").unwrap().expect("matched");
    let m = cap.name("foo-bar").expect("group found");
    assert_eq!(m.as_str(), "hello");

    // CSS-style name
    let regex = common::regex(r"(?<data-value>\d+)");
    let cap = regex.captures("42").unwrap().expect("matched");
    let m = cap.name("data-value").expect("group found");
    assert_eq!(m.as_str(), "42");

    // Python syntax with hyphen
    let regex = common::regex(r"(?P<my-group>[a-z]+)");
    let cap = regex.captures("hello").unwrap().expect("matched");
    let m = cap.name("my-group").expect("group found");
    assert_eq!(m.as_str(), "hello");

    // Single-quote syntax with hyphen
    let regex = common::regex(r"(?'my-group'[a-z]+)");
    let cap = regex.captures("hello").unwrap().expect("matched");
    let m = cap.name("my-group").expect("group found");
    assert_eq!(m.as_str(), "hello");

    // Name with special characters
    let regex = common::regex(r"(?<#tag>\w+)");
    let cap = regex.captures("hello").unwrap().expect("matched");
    let m = cap.name("#tag").expect("group found");
    assert_eq!(m.as_str(), "hello");

    // Multiple unrestricted groups
    let regex = common::regex(r"(?<first-name>\w+)\s+(?<last-name>\w+)");
    let cap = regex.captures("John Doe").unwrap().expect("matched");
    assert_eq!(cap.name("first-name").unwrap().as_str(), "John");
    assert_eq!(cap.name("last-name").unwrap().as_str(), "Doe");
}

#[test]
fn capture_names_with_unrestricted_group_names() {
    let regex = common::regex(r"(?<foo-bar>\w+)\s+(?<baz-qux>\w+)");
    let names: Vec<_> = regex.capture_names().collect();
    assert_eq!(names[0], None); // group 0 is unnamed
                                // The order of named groups is: foo-bar=1, baz-qux=2
    assert_eq!(names[1], Some("foo-bar"));
    assert_eq!(names[2], Some("baz-qux"));
    assert_eq!(names.len(), 3);
}

#[test]
fn capture_after_zero_repeated_group_with_trailing_lookahead() {
    // The trailing lookahead is rewritten to an explicit group 0, which shifts the group numbers
    let regex = common::regex(r"x(a){0}(y)(?=z)");
    let caps = regex.captures("xyz").unwrap().expect("matched");
    assert_eq!(caps.get(0).unwrap().as_str(), "xy");
    assert!(caps.get(1).is_none());
    assert_eq!(caps.get(2).unwrap().as_str(), "y");
}
