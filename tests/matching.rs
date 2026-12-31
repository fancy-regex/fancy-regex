use fancy_regex::{BytesMode, Error, ParseError, RegexBuilder, RegexInput, RuntimeError};

mod common;

#[test]
fn control_character_escapes() {
    common::assert_is_match(r"\a", "\x07");
    common::assert_is_match(r"\e", "\x1B");
    common::assert_is_match(r"\f", "\x0C");
    common::assert_is_match(r"\n", "\x0A");
    common::assert_is_match(r"\r", "\x0D");
    common::assert_is_match(r"\t", "\x09");
    common::assert_is_match(r"\v", "\x0B");
}

#[test]
fn character_class_escapes() {
    common::assert_is_match(r"[\[]", "[");
    common::assert_is_match(r"[\^]", "^");

    // The regex crate would reject the following because it's not necessary to escape them.
    // Other engines allow to escape any non-alphanumeric character.
    common::assert_is_match(r"[\<]", "<");
    common::assert_is_match(r"[\>]", ">");
    assert_match(r"[\.]", ".");
    common::assert_is_match(r"[\ ]", " ");

    // Character class escape
    common::assert_is_match(r"[\d]", "1");

    // Control characters
    common::assert_is_match(r"[\e]", "\x1B");
    common::assert_is_match(r"[\n]", "\x0A");

    // `]` can be unescaped if it's right after `[`
    common::assert_is_match(r"[]]", "]");
    // `]` can be unescaped even after `[^`
    common::assert_is_match(r"[^]]", "a");
}

#[test]
fn character_class_nested() {
    assert_match(r"[[a][bc]]", "c");
    assert_match(r"[a[^b]]", "c");
}

#[test]
fn character_class_intersection() {
    let pattern = r"[\w&&a-c]";
    assert_match(pattern, "c");
    assert_no_match(pattern, "d");

    let pattern = r"[[0-9]&&[^4]]";
    assert_match(pattern, "1");
    assert_no_match(pattern, "4");

    // Test nested classes with [^]...] pattern where the first ] is a literal character
    let pattern = r"[[a]&&[^]b]]";
    assert_match(pattern, "a");
    assert_no_match(pattern, "]");
    assert_no_match(pattern, "b");

    // Test with unicode properties and intersection
    let pattern = r#"[[\p{L}]&&[^]abc]]"#;
    assert_match(pattern, "x");
    assert_no_match(pattern, "]");
    assert_no_match(pattern, "a");

    let pattern = r#"[[\p{S}\p{P}]&&[^]"'(),;\[_`{}]]"#;
    assert_match(pattern, "!");
    assert_no_match(pattern, "]");
    assert_no_match(pattern, ",");
}

#[test]
fn alternation_with_empty_arm() {
    common::assert_is_match(r"^(a|)$", "a");
    common::assert_is_match(r"^(a|)$", "");
    common::assert_is_match(r"^(|a)$", "a");
    common::assert_is_match(r"^(|a)$", "");
    common::assert_is_match(r"a|", "a");
    common::assert_is_match(r"a|", "");
    common::assert_is_match(r"|a", "a");
    common::assert_is_match(r"|a", "");
    common::assert_no_match(r"^(a|)$", "b");
}

#[test]
fn nested_repeats_match_same_language() {
    fn assert_oniguruma_is_match(pattern: &str, text: &str) {
        let re = RegexBuilder::new(pattern)
            .oniguruma_mode(true)
            .build()
            .unwrap();
        assert!(re.is_match(text).unwrap());
    }

    fn assert_oniguruma_no_match(pattern: &str, text: &str) {
        let re = RegexBuilder::new(pattern)
            .oniguruma_mode(true)
            .build()
            .unwrap();
        assert!(!re.is_match(text).unwrap());
    }

    assert_oniguruma_is_match(r"^(x+){1,}$", "xxx");
    assert_oniguruma_no_match(r"^(x+){1,}$", "xxy");
    assert_oniguruma_is_match(r"^(x*){1,}$", "");
    assert_oniguruma_is_match(r"^(x*){1,}$", "xxx");
    assert_oniguruma_is_match(r"^(x?){1,}$", "");
    assert_oniguruma_is_match(r"^(x?){1,}$", "xxx");
}

#[test]
fn case_insensitive_character_class() {
    common::assert_is_match(r"^(?i)[a-z]+$", "aB");
}

#[test]
fn case_insensitive_property() {
    assert_match(r"(?i)\p{Ll}", "A");
    assert_match(r"(?i)\p{Ll}", "a");
    assert_match(r"(?-i)\p{Ll}", "a");
    assert_no_match(r"(?-i)\p{Ll}", "A");

    assert_match(r"(?i)\p{Lowercase_Letter}", "A");
    assert_match(r"(?i)\p{Lowercase_Letter}", "a");
    assert_match(r"(?-i)\p{Lowercase_Letter}", "a");
    assert_no_match(r"(?-i)\p{Lowercase_Letter}", "A");

    assert_match(r"(?i)\p{Lu}", "A");
    assert_match(r"(?i)\p{Lu}", "a");
    assert_match(r"(?-i)\p{Lu}", "A");
    assert_no_match(r"(?-i)\p{Lu}", "a");
}

#[test]
fn case_insensitive_escape() {
    assert_match(r"(?i)\x61", "a");
    assert_match(r"(?i)\x61", "A");
    assert_match(r"(?i)\x41", "A");
    assert_match(r"(?i)\x41", "a");
}

#[test]
fn case_insensitive_unicode_escape() {
    // Ñ (U+00D1) and ñ (U+00F1) are case variants, both non-ASCII
    // (Latin-1 Supplement block).
    assert_match(r"(?i)\u{00D1}", "ñ");
    assert_match(r"(?i)\u{00D1}", "Ñ");
    assert_match(r"(?i)\u{00F1}", "Ñ");
    assert_match(r"(?i)\u{00F1}", "ñ");
    assert_no_match(r"(?i)\u{00F1}", "n");
    assert_no_match(r"(?i)\u{00F1}", "N");
    assert_no_match(r"(?i)\u{00D1}", "n");
    assert_no_match(r"(?i)\u{00D1}", "N");

    // Lithuanian letter
    assert_match(r"(?i)\u{0116}", "ė");
    assert_match(r"(?i)\u{0116}", "Ė");
    assert_match(r"(?i)\u{0117}", "Ė");
    assert_match(r"(?i)\u{0117}", "ė");
    assert_no_match(r"(?i)\u{0116}", "e");
    assert_no_match(r"(?i)\u{0116}", "E");
    assert_no_match(r"(?i)\u{0117}", "E");
    assert_no_match(r"(?i)\u{0117}", "e");

    // \xFF (ÿ, U+00FF) is a high byte produced by a \xHH escape, so the
    // parser emits it as `LiteralBytes` rather than `Literal`. Under (?i) it
    // must still fold to its case variant Ÿ (U+0178) — this is the regression
    // test for the fix that re-introduced the `casei` flag on `LiteralBytes`.
    assert_match(r"(?i)\xFF", "ÿ");
    assert_match(r"(?i)\xFF", "Ÿ");
    // A non-case-folded letter must not match
    assert_no_match(r"(?i)\xFF", "a");
    // Anchored: two codepoints must not collapse into one match
    assert_no_match(r"^(?i)\xFF$", "ÿÿ");
}

#[test]
fn atomic_group() {
    common::assert_is_match(r"^a(?>bc|b)c$", "abcc");
    common::assert_no_match(r"^a(?>bc|b)c$", "abc");

    // Look-ahead forces use of VM
    common::assert_is_match(r"^a(bc(?=d)|b)cd$", "abcd");
    common::assert_no_match(r"^a(?>bc(?=d)|b)cd$", "abcd");
}

#[test]
fn inline_flags_are_scoped_to_group() {
    assert_match(r"^(a(?i)b)c$", "aBc");
    assert_no_match(r"^(a(?i)b)c$", "aBC");
    assert_no_match(r"^(?<n>a(?i)b)c$", "aBC");
    assert_no_match(r"^(?>a(?i)b)c$", "aBC");
    assert_no_match(r"^(?=a(?i)b)abc$", "aBC");
    assert_no_match(r"^(a)?(?(1)(?i)b|c)d$", "aBD");
    assert_match(r"(?x)^ (a(?-x) b) c $", "a bc");
    assert_no_match(r"(?x)^ (a(?-x) b) c $", "a b c");
}

#[test]
fn inline_flags_scope_across_alternatives_in_oniguruma_mode() {
    fn oniguruma_is_match(pattern: &str, text: &str) -> bool {
        let re = RegexBuilder::new(pattern)
            .oniguruma_mode(true)
            .build()
            .unwrap();
        re.is_match(text).unwrap()
    }

    // (?i) in a later alternative applies to that alternative tail only.
    assert!(oniguruma_is_match("^(?:ab|c(?i)d|e)$", "ab"));
    assert!(oniguruma_is_match("^(?:ab|c(?i)d|e)$", "cd"));
    assert!(oniguruma_is_match("^(?:ab|c(?i)d|e)$", "cD"));
    assert!(oniguruma_is_match("^(?:ab|c(?i)d|e)$", "ce"));
    assert!(oniguruma_is_match("^(?:ab|c(?i)d|e)$", "cE"));
    assert!(!oniguruma_is_match("^(?:ab|c(?i)d|e)$", "e"));
    assert!(!oniguruma_is_match("^(?:ab|c(?i)d|e)$", "E"));
    assert!(!oniguruma_is_match("^(?:ab|c(?i)d|e)$", "AB"));

    // Mid-branch flag affects rest of that alternation/group scope.
    assert!(oniguruma_is_match("^(?:ab(?i)c|d)e$", "abce"));
    assert!(oniguruma_is_match("^(?:ab(?i)c|d)e$", "abCe"));
    assert!(oniguruma_is_match("^(?:ab(?i)c|d)e$", "abde"));
    assert!(oniguruma_is_match("^(?:ab(?i)c|d)e$", "abDe"));
    assert!(!oniguruma_is_match("^(?:ab(?i)c|d)e$", "abcE"));
}

#[test]
fn control_escapes_in_oniguruma_mode() {
    fn oniguruma_is_match(pattern: &str, text: &str) -> bool {
        let re = RegexBuilder::new(pattern)
            .oniguruma_mode(true)
            .build()
            .unwrap();
        re.is_match(text).unwrap()
    }

    assert!(oniguruma_is_match(r"^\ca\cZ\c?$", "\x01\x1a\x7f"));
    assert!(oniguruma_is_match(r"^\C-b$", "\x02"));
    assert!(oniguruma_is_match(r"^\c\\$", "\x1c"));
    assert!(oniguruma_is_match(r"^q[\c\\]$", "q\x1c"));
    assert!(!oniguruma_is_match(r"^\ca$", "a"));
    // in a pattern which uses the backtracking VM
    assert!(oniguruma_is_match(r"^(\cA)\1\C-[$", "\x01\x01\x1b"));
    assert!(oniguruma_is_match(r"^\cJ(?=\cM)", "\n\r"));
}

#[test]
fn control_escapes_are_invalid_outside_oniguruma_mode() {
    for pattern in [r"\ca", r"\C-b", r"[\ca]"] {
        let result = RegexBuilder::new(pattern).build();
        assert!(
            matches!(
                result,
                Err(Error::ParseError(_, ParseError::InvalidEscape(_)))
            ),
            "Expected '{}' to be an invalid escape, but was: {:?}",
            pattern,
            result
        );
    }
}

#[test]
fn failed_condition_keeps_enclosing_group_atomic() {
    // A condition that fails inside an atomic group or a possessive repeat must
    // not let a later failure backtrack into that group.
    common::assert_no_match(r"(z)?(?>a*(?(1)x))a", "aaa");
    common::assert_no_match(r"(z)?(?>a*(?(1)x|))a", "aaa");
    common::assert_no_match(r"(z)?(?>(?(1)x|a)*)a", "aaa");
    common::assert_no_match(r"(z)?(?:a(?(1)x))*+a", "aaa");
    common::assert_no_match(r"(z)?(?:a(?(1)x))++a", "aaa");
    common::assert_is_match(r"(z)?(?:a(?(1)x))*a", "aaa");
}

#[test]
fn is_match_input_respects_range_without_slicing() {
    let re = RegexBuilder::new(r"\bat\b").build().unwrap();
    assert!(!re
        .is_match_input(RegexInput::new("batter").range(1..3))
        .unwrap());

    let re = RegexBuilder::new(r"(?=(foo))\1(?=bar)").build().unwrap();
    assert!(re
        .is_match_input(RegexInput::new("foobar").range(0..3))
        .unwrap());
}

#[test]
fn vm_delegated_suffix_respects_range_end() {
    // ClassSeq trailing repeat after lookbehind: must cap at range.end.
    let re = common::regex(r"(?<=hello )\w+");
    assert_eq!(
        re.find_input(RegexInput::new("hello world").range(6..9))
            .unwrap()
            .map(|m| (m.start(), m.end(), m.as_str())),
        Some((6, 9, "wor"))
    );

    // Capturing ClassSeq after lookbehind.
    let re = common::regex(r"(?<=hello )(\w+)");
    let caps = re
        .captures_input(RegexInput::new("hello world").range(6..9))
        .unwrap()
        .unwrap();
    assert_eq!(caps.get(0).map(|m| m.as_str()), Some("wor"));
    assert_eq!(caps.get(1).map(|m| m.as_str()), Some("wor"));

    // Delegate (alternation + repeat) after lookbehind, with and without captures.
    let re = common::regex(r"(?<=x)(?:a+|b+)");
    assert_eq!(
        re.find_input(RegexInput::new("xaaaa").range(1..3))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((1, 3))
    );
    let re = common::regex(r"(?<=x)(a+|b+)");
    let caps = re
        .captures_input(RegexInput::new("xaaaa").range(1..3))
        .unwrap()
        .unwrap();
    assert_eq!(caps.get(0).map(|m| m.as_str()), Some("aa"));
    assert_eq!(caps.get(1).map(|m| m.as_str()), Some("aa"));

    // Delegated suffix after backreference.
    let re = common::regex(r"(?=(a))\1a+");
    assert_eq!(
        re.find_input(RegexInput::new("aaaa").range(0..2))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 2))
    );

    // Atomic group delegates its body; must cap at range.end while hoisted
    // trailing lookahead still inspects past range.end.
    let re = common::regex(r"(?>a+)");
    assert_eq!(
        re.find_input(RegexInput::new("aaaa").range(0..2))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 2))
    );
    let re = common::regex(r"(?<=x)(?>a+|b+)(?=a\w+)");
    assert_eq!(
        re.find_input(RegexInput::new("xaaaab").range(1..3))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((1, 3))
    );

    // Word boundary inside ClassSeq/Delegate must still inspect the full haystack.
    let re = common::regex(r"(?<=x)\w+\b");
    assert!(re
        .find_input(RegexInput::new("xabcd").range(1..3))
        .unwrap()
        .is_none());
    assert_eq!(
        re.find_input(RegexInput::new("xab cd").range(1..3))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((1, 3))
    );

    // Negative lookahead must still inspect past range.end.
    let re = common::regex(r"(?=(foo))\1(?!bar\w+)");
    assert!(re
        .find_input(RegexInput::new("foobarbaz").range(0..3))
        .unwrap()
        .is_none());
    assert_eq!(
        re.find_input(RegexInput::new("foobaz").range(0..3))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 3))
    );

    // Subroutine called in match 0 (bounded) and inside lookahead (unbounded).
    let re = common::regex(r"(a+)(?=\g<1>)");
    assert_eq!(
        re.find_input(RegexInput::new("aaaa").range(0..2))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 2))
    );

    // Backtracking VM prefix before a bounded trailing Delegate must not panic
    // when the prefix momentarily advances past range.end.
    let re = common::regex(r"(?=(a))\1a+a");
    assert_eq!(
        re.find_input(RegexInput::new("aaaa").range(0..3))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((0, 3))
    );

    // Multi-byte UTF-8 character crossing range.end in UnicodeBytes mode.
    let re = RegexBuilder::new(r"(?<=x)\w+")
        .bytes_mode(BytesMode::UnicodeBytes)
        .build()
        .unwrap();
    // "xaé" = b"xa\xc3\xa9", range 1..3 cuts through the 2-byte 'é' -> matches "a" (1..2).
    assert_eq!(
        re.find_input(RegexInput::new("xaé".as_bytes()).range(1..3))
            .unwrap()
            .map(|m| (m.start(), m.end())),
        Some((1, 2))
    );
}

#[test]
fn is_match_input_respects_anchored() {
    for (pattern, haystack, match_pos) in [
        (r"abc", "zabc", 1),
        (r"foo(?=bar)", "zfoobar", 1),
        (r"(a)\1", "zaa", 1),
    ] {
        let re = common::regex(pattern);
        assert!(
            !re.is_match_input(RegexInput::new(haystack).anchored(true))
                .unwrap(),
            "{pattern:?} should not match anchored at 0 in {haystack:?}"
        );
        assert!(
            re.is_match_input(RegexInput::new(haystack).from_pos(match_pos).anchored(true))
                .unwrap(),
            "{pattern:?} should match anchored at {match_pos} in {haystack:?}"
        );
        assert!(
            re.is_match_input(
                RegexInput::new(haystack)
                    .range(match_pos..haystack.len())
                    .anchored(true)
            )
            .unwrap(),
            "{pattern:?} should match anchored at range start {match_pos} in {haystack:?}"
        );
    }
}

#[test]
fn backtrack_limit_hit_when_not_seeking() {
    // Disable the seek pre-filter so the backtracking VM actually explores all positions and
    // hits the limit.  With seek enabled the engine would correctly determine there is no `c`
    // in the haystack and return `None` immediately without backtracking.
    let re = RegexBuilder::new(r"(?i)(a|b|ab)*(?>c)")
        .backtrack_limit(100_000)
        .seek(false)
        .build()
        .expect("regex to compile successfully");
    let s = "abababababababababababababababababababababababababababab";
    let result = re.is_match(s);
    assert!(result.is_err());
    match result.err() {
        Some(Error::RuntimeError(RuntimeError::BacktrackLimitExceeded)) => {}
        _ => panic!("Expected RuntimeError::BacktrackLimitExceeded"),
    }

    // The same behaviour must hold in bytes mode.
    let re = RegexBuilder::new(r"(?i)(a|b|ab)*(?>c)")
        .bytes_mode(BytesMode::Ascii)
        .backtrack_limit(100_000)
        .build()
        .expect("regex to compile successfully");
    let s = b"abababababababababababababababababababababababababababab";
    let result = re.is_match(s);
    assert!(result.is_err());
    match result.err() {
        Some(Error::RuntimeError(RuntimeError::BacktrackLimitExceeded)) => {}
        _ => panic!("Expected RuntimeError::BacktrackLimitExceeded"),
    }
}

#[test]
fn backtrack_limit_not_applicable_when_seeking() {
    // Enable the seek pre-filter so the backtracking VM would only explore all positions
    // which could match.  With seek enabled the engine will correctly determine there is no `c`
    // in the haystack and return `None` immediately without backtracking.
    let re = RegexBuilder::new(r"(?i)(a|b|ab)*(?>c)")
        .backtrack_limit(1)
        .seek(true)
        .build()
        .expect("regex to compile successfully");
    let s = "abababababababababababababababababababababababababababab";
    let result = re.is_match(s);
    assert!(result.is_ok());
    assert!(!result.unwrap());
}

#[test]
fn can_find_matches_when_seeking() {
    let re = RegexBuilder::new(r"(abc|def)\1")
        .seek(true)
        .build()
        .expect("regex to compile successfully");
    let s = "abcdefabcdefabcdefdef";
    let result = re.is_match(s);
    assert!(result.is_ok());
    assert!(result.unwrap());
}

#[test]
fn end_of_hard_expression_cannot_be_delegated() {
    common::assert_is_match(r"(?!x)(?:a|ab)c", "abc");
    // If `(?:a|ab)` is delegated, there's no backtracking and `a` matches and `ab` is never tried.
    common::assert_is_match(r"((?!x)(?:a|ab))c", "abc");
}

#[test]
fn issue103() {
    assert_no_match(r"(([ab]+)\1b)", "babab");
}

#[test]
fn backreference_validity_checker() {
    common::assert_is_match(r"(a)(?(1))", "a");
    common::assert_is_match(r"(?<group1>a)(?('group1'))b", "ab");
    common::assert_is_match(r"(a)(b)?(?(2))", "ab");
    common::assert_no_match(r"(a)(b)?(?(2))", "a");
    common::assert_is_match(r"(a)(b?)(?(2))", "a");
}

#[test]
fn conditional_with_backref_validity() {
    assert_match(r"(a)?b(?(1)c|d)", "bd");
    assert_match(r"(a)?b(?(1)c|d)", "abc");
    assert_match(r"(?<group1>a)?b(?(<group1>)c|d)", "abc");
    assert_no_match(r"(a)?b(?(1)c|d)", "bc");
    assert_no_match(r"^(a)?b(?(1)c|d)$", "abd");
}

#[test]
fn conditional_with_two_empty_branches() {
    // Unlike `(?(1))`, these match even though the group is unset
    assert_match(r"(a)?(?(1)|)b", "b");
    assert_match(r"(?<group1>a)?(?('group1')|)b", "b");
    assert_match(r"((?(1)|))b", "b");
}

#[test]
fn conditional_with_consuming_condition() {
    assert_match(r"^(?(ab)c|d)$", "abc");
    assert_no_match(r"^(?(ab)c|d)$", "abd");
    assert_no_match(r"^(?(ab)c|d)$", "ad");

    assert_match(r"^(?(\d)abc|\d!)$", "5abc");
    assert_no_match(r"^(?(\d)abc|\d!)$", "5!");
}

#[test]
fn conditional_with_lookaround_condition() {
    assert_match(r"^(?((?=\d))\w+|!)$", "!");
    assert_match(r"^(?((?=\d))\w+|!)$", "5abc");
    assert_match(r"^(?((?=\d))abc)$", "");
    assert_match(r"^(?((?=\w))abc)$", "abc");
    assert_no_match(r"^(?((?=\d))\wabc|\d!)$", "5!");
}

#[test]
fn conditional_with_group_of_alternatives_as_true_branch() {
    // The `|` inside the group belongs to the true branch, so there is no false branch.
    assert_match(r"^(x)?(?(1)(?:a|b))$", "");
    assert_no_match(r"^(x)?(?(1)(?:a|b))$", "b");
    assert_match(r"^(x)?(?(1)(?:a|b))$", "xb");
    assert_no_match(r"^(x)?(?(1)(?:a|b))$", "x");
    assert_match(r"^(?((?=\d))(?:\d|!))$", "");
    assert_no_match(r"^(?((?=\d))(?:\d|!))$", "!");
}

#[test]
fn backrefs() {
    common::assert_is_match(r"(abc)\1", "abcabc");
    common::assert_is_match(r"(abc|def)\1", "abcabc");
    common::assert_no_match(r"(abc|def)\1", "abcdef");
    common::assert_is_match(r"(abc|def)\1", "defdef");

    common::assert_no_match(r"(abc|def)\1", "abcABC");
    common::assert_is_match(r"(abc|def)(?i:\1)", "abcABC");
    common::assert_is_match(r"(abc|def)(?i:\1)", "abcAbc");
    common::assert_no_match(r"(abc|def)(?i:\1)", "abcAB");
    common::assert_no_match(r"(abc|def)(?i:\1)", "abcdef");

    assert_match(r"(δ)(?i:\1)", "δΔ");
    assert_no_match(r"(δ)\1", "δΔ");
    assert_no_match(r"(δδ)\1", "δΔfoo");
    assert_no_match(r"(δδ)\1", "δΔ");

    common::assert_is_match(r"(.)(?i:\1)", "\\\\");
    common::assert_is_match(r"(.)(?i:\1)", "((");

    assert_match(r"(.)(?i:\1)", "įĮ");
    assert_no_match(r"(.)(?i:\1)", "įi");
    assert_no_match(r"(.)(?i:\1)", "įĖ");

    assert_match(r"(?i)(?<word>\w+)\s+\k<word>", "Greek : δ Δ");
}

#[test]
fn backrefs_casei_unicode_fold_orbits() {
    // Simple case folding relates all of σ/ς/Σ, so these match.
    assert_match(r"(σ)(?i:\1)", "σς");
    assert_match(r"(Σ)(?i:\1)", "Σς");
    // Simple folding is not full folding: ß does not fold to ss.
    assert_no_match(r"(ß)(?i:\1)", "ßss");
    // The backref must match the folded text exactly, character by character:
    // `sa` matches `ſa`, but the text after it is not part of the match, and a
    // text that only partly folds to the captured one is not a match.
    assert_match(r"(ſa)(?i:\1)", "ſasab");
    assert_no_match(r"^(ſa)(?i:\1)$", "ſasab");
    assert_no_match(r"(ſa)(?i:\1)", "ſasb");
    // Fold orbits whose members differ in UTF-8 length (ſ U+017F vs s,
    // K U+212A vs k, Å U+212B vs å) match too: the backref compares the
    // text character by character instead of over a window sized in bytes
    // from the captured text.
    assert_match(r"(å)(?i:\1)", "å\u{212B}");
    assert_match(r"(s)(?i:\1)", "sſ");
}

#[test]
fn backrefs_casei_fold_with_different_utf8_lengths() {
    // Simple case folding relates characters whose UTF-8 encodings differ in
    // length, so the text matched by a case-insensitive backref can be longer
    // or shorter in bytes than the captured text.
    assert_match(r"(?i)(.)\1", "K\u{212A}"); // K / KELVIN SIGN, 1 vs 3 bytes
    assert_match(r"(?i)(.)\1", "\u{212A}k"); // 3 vs 1 bytes
    assert_match(r"(?i)(.)\1", "s\u{17F}"); // s / LONG S, 1 vs 2 bytes
    assert_match(r"(?i)(.)\1", "\u{DF}\u{1E9E}"); // ß / ẞ, 2 vs 3 bytes
    assert_match(r"(?i)(.)\1", "\u{3A9}\u{2126}"); // Ω / OHM SIGN, 2 vs 3 bytes
    assert_match(r"(?i)(ks)\1", "ks\u{212A}\u{17F}");
    assert_no_match(r"(?i)(.)\1", "K\u{17F}");
    assert_no_match(r"(?i)(ks)\1", "ks\u{212A}");

    // The backref consumes the whole folded character, so the rest of the
    // pattern continues after it.
    assert_match(r"(?i)^(s)\1x$", "s\u{17F}x");
    assert_eq!(
        common::regex(r"(?i)(k)\1")
            .find("a\u{212A}kb")
            .unwrap()
            .unwrap()
            .as_str(),
        "\u{212A}k"
    );
    assert_eq!(
        common::regex(r"(?i)(k)\1")
            .find("ak\u{212A}b")
            .unwrap()
            .unwrap()
            .as_str(),
        "k\u{212A}"
    );
}

#[test]
fn easy_trailing_positive_lookaheads() {
    common::assert_is_match(r"(?=c)", "abcabc");
    common::assert_is_match(r"abc(?=abc)", "abcabc");
    common::assert_no_match(r"abc(?=abc)", "abcdef");
    common::assert_is_match(r"abc(?=a|b)", "abcabc");
    common::assert_no_match(r"abc(?=a|f)", "f");
}

#[test]
fn hard_trailing_positive_lookaheads() {
    common::assert_is_match(r"(abc|def)(?=\1)", "defdef");
    common::assert_is_match(r"(abc|def)(?=a(?!b))", "abca");
    common::assert_is_match(r"(abc|def)(?=a(?!b))", "abcaa");
    common::assert_no_match(r"(abc|def)(?=a(?!b))", "abcabc");
}

#[test]
fn lookbehind_with_emoji_in_char_class() {
    // the Delegate Expr which gets parsed is analyzed as having min_size 1.
    // Emojis typically consist of multiple bytes, but the lookbehind
    // still behaves correctly
    assert_match(r"(?<=[🎯])\s+z", "🎯   z");
}

#[test]
fn word_boundary_brace_syntax() {
    // \b{start}
    assert_match(r"\b{start}world", "hello world");
    assert_no_match(r"\b{start}world", "helloworld");
    assert_match(r"\b{start}test", "test case");
    assert_no_match(r"\b{start}test", "contest");
    assert_no_match(r"\b{start}-test", "run --test");

    // \b{start-half}
    assert_match(r"\b{start-half}world", "hello world");
    assert_no_match(r"\b{start-half}world", "helloworld");
    assert_match(r"\b{start-half}test", "test case");
    assert_no_match(r"\b{start-half}test", "contest");
    assert_match(r"\b{start-half}-test", "run --test"); // different from \b{start}

    // \b{end}
    assert_match(r"world\b{end}", "hello world");
    assert_no_match(r"world\b{end}", "worldhello");
    assert_match(r"test\b{end}", "run test");
    assert_no_match(r"test\b{end}", "testing");
    assert_no_match(r"-1-\b{end}", "chapter -1-");

    // \b{end-half}
    assert_match(r"world\b{end-half}", "hello world");
    assert_no_match(r"world\b{end-half}", "worldhello");
    assert_match(r"test\b{end-half}", "run test");
    assert_no_match(r"test\b{end-half}", "testing");
    assert_match(r"-1-\b{end-half}", "chapter -1-");

    // repetition
    assert_match(r"\b\bworld", "hello world");
    assert_match(r"\b{2}world", "hello world");
    assert_no_match(r"\b{2}orld", "hello world");
    assert_match(r"world\b{,3}", "hello world");
    assert_match(r"\B{5}est", "run test");
    assert_no_match(r"\B{2}test", "run test");

    // `\b{start}` <=> `\<` and `\b{end}` <=> `\>`
    let test_cases = [
        ("hello world", r"\b{start}world", r"\<world"),
        ("hello world", r"world\b{end}", r"world\>"),
        ("hello world there", r"\b{start}world\b{end}", r"\<world\>"),
    ];

    for (text, b_pattern, angle_pattern) in test_cases {
        let b_result = match_text(b_pattern, text);
        let angle_result = match_text(angle_pattern, text);
        assert_eq!(
            b_result, angle_result,
            "Pattern '{}' and '{}' should match '{}' equivalently",
            b_pattern, angle_pattern, text
        );
    }
}

#[test]
fn general_newline_escape() {
    // Test \R matching \r\n (two characters)
    common::assert_is_match(r"\R", "\r\n");

    // Test \R matching single newline characters
    common::assert_is_match(r"\R", "\n");
    common::assert_is_match(r"\R", "\r");
    common::assert_is_match(r"\R", "\x0B"); // \v
    common::assert_is_match(r"\R", "\x0C"); // \f

    // Test \R in patterns
    common::assert_is_match(r"a\Rb", "a\r\nb");
    common::assert_is_match(r"a\Rb", "a\nb");
    common::assert_is_match(r"a\Rb", "a\rb");

    // Test that \R doesn't backtrack from \r\n to \r
    // If we have \r\n followed by something that must match \n,
    // \R should match \r\n as a unit and fail, not backtrack to match just \r
    common::assert_no_match(r"\R\n", "\r\n");

    // Test multiple \R in a pattern
    common::assert_is_match(r"\R\R", "\n\r");
    common::assert_is_match(r"\R\R", "\r\n\n");

    // Test \R doesn't match other characters
    common::assert_no_match(r"^\R$", "a");
    common::assert_no_match(r"^\R$", " ");
    common::assert_no_match(r"^\R$", "");
}

#[test]
fn general_newline_escape_unicode() {
    // Test Unicode newline characters (U+0085, U+2028, U+2029)
    assert_match(r"\R", "\u{0085}"); // NEL (Next Line)
    assert_match(r"\R", "\u{2028}"); // LS (Line Separator)
    assert_match(r"\R", "\u{2029}"); // PS (Paragraph Separator)

    // Test in patterns
    assert_match(r"a\Rb", "a\u{0085}b");
    assert_match(r"a\Rb", "a\u{2028}b");
}

#[test]
fn general_newline_not_in_character_class() {
    // \R inside character class should be treated as literal R
    assert_match(r"[\R]", "R");
    assert_no_match(r"[\R]", "\n");
    assert_no_match(r"[\R]", "\r\n");
}

#[test]
fn crlf_flag_multiline() {
    // (?mR) treats \r\n as a single line ending for ^ and $
    let pattern = r"(?mR)^test$";
    assert_match(pattern, "test");
    assert_match(pattern, "\r\ntest\r\n");
    assert_match(pattern, "test\r\n");
    assert_match(pattern, "\r\ntest");
    // In CRLF mode bare \r is also treated as a line ending
    assert_match(pattern, "\rtest\r");
    // ^ should not match between \r and \n (they form a single unit)
    assert_no_match(r"(?mR)^\ntest$", "\r\ntest");
    // In non-CRLF multiline mode, \r is not a line ending
    assert_no_match(r"(?m)^test$", "\rtest\r");
    // Works with a lookahead (hard/fancy regex)
    assert_match(r"(?mR)(?=^test$)^\w+$", "\r\ntest\r\n");
}

#[test]
fn crlf_flag_dot() {
    // In CRLF mode, `.` does not match `\r` or `\n`
    assert_no_match(r"(?R).", "\r");
    assert_no_match(r"(?R).", "\n");
    assert_no_match(r"(?R).", "\r\n");
    // But it still matches other characters
    assert_match(r"(?R).", "a");
    assert_match(r"(?R).", " ");
    // Same via the backtracking VM (hard/fancy path)
    assert_no_match(r"(?R)(?=).", "\r");
    assert_no_match(r"(?R)(?=).", "\n");
    // Without CRLF mode, `.` matches `\r` but not `\n`
    assert_match(r".", "\r");
    assert_no_match(r".", "\n");
}

#[test]
fn crlf_flag_oniguruma_any_char() {
    // Regardless of mode, \O always matches any character
    // including newline and carriage return
    let test_pattern = |pattern: &str| {
        assert_match(pattern, "\r");
        assert_match(pattern, "\n");
        assert_match(pattern, "\t");
        assert_match(pattern, "╔");
        assert_match(pattern, "a");
        assert_match(pattern, "š");
        assert_no_match(pattern, "");
    };

    test_pattern(r"(?R)\O");
    test_pattern(r"\O");
}

#[test]
fn repeat_minimum_holds_when_loop_runs_again() {
    // The lookahead runs once per position. Its loop must still match at least twice
    // at the second position, regardless of where the first run left off.
    assert_no_match(r"(?:(?=(?:a|(?=b)){2,})a){2}", "aa");
    assert_no_match(r"(?:(?=(?:a|(?=b)){2,}?)a){2}", "aa");
    assert_match(r"(?:(?=(?:a|(?=b)){2,})a){2}", "aab");
    assert_match(r"(?:(?=(?:a|(?=b)){2,}?)a){2}", "aab");

    let m = common::regex(r"(?:(?=(?:a|(?=b)){2,})a)+")
        .find("aa")
        .unwrap()
        .unwrap();
    assert_eq!(m.range(), 0..1);
}

#[test]
fn repeat_minimum_after_empty_iteration() {
    // The first iteration can only match empty at the start, a later one has to
    // consume the `a`s.
    assert_match(r"(?:(?=^)a*){2,}b", "aab");
    assert_match(r"(?:(?=^)a*){2,}?b", "aab");
    assert_match(r"(?:(^)\1a*){2,}b", "aab");
    assert_match(r"(?:(^)\1a*){2,}?b", "aab");

    let m = common::regex(r"(?:^(?=)a*){3,}")
        .find("aa")
        .unwrap()
        .unwrap();
    assert_eq!(m.range(), 0..2);
}

#[test]
fn repeat_minimum_runs_iterations_that_read_own_captures() {
    // Only the first iteration can match empty, as it sets group 1.
    assert_no_match(r"^(?:(?(1)a|())){3,}$", "");
    assert_no_match(r"^(?:(?(1)a|())){3,}$", "a");
    assert_match(r"^(?:(?(1)a|())){3,}$", "aa");
    assert_no_match(r"^(?:(?(1)a|())){3,}?$", "a");
}

#[test]
fn repeat_minimum_after_empty_iteration_stays_fast() {
    let text = "a".repeat(200);
    assert_no_match(r"(?:(?=)|a){50,}b", &text);
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_match(re: &str, text: &str) {
    let result = match_text(re, text);
    assert_eq!(
        result, true,
        "Expected regex '{}' to match text '{}'",
        re, text
    );
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn assert_no_match(re: &str, text: &str) {
    let result = match_text(re, text);
    assert_eq!(
        result, false,
        "Expected regex '{}' to not match text '{}'",
        re, text
    );
}

#[test]
fn ambiguous_concat_repeat_optional_edges_anchored() {
    // Regression test for the quantifier-simplification bug introduced in #326:
    // an optional literal between two optional repeats of the same atom must not
    // have its edges widened to unbounded, which would swallow the end anchor.
    assert_no_match(r"^.?a?.?$", "aba");
    assert_no_match(r"^.?a?.?$", "abab");
    assert_no_match(r"^[^x]?a?[^x]?$", "aba");
    assert_no_match(r"^.?a?.?.?$", "abab");
    // Legitimate matches must still succeed.
    assert_match(r"^.?a?.?$", "a");
    assert_match(r"^.?a?.?$", "");
    assert_match(r"^.?a?.?$", "ab");
    assert_match(r"^.?a?.?$", "aa");
}

#[test]
fn optimize_matches_identical_to_default() {
    let cases: &[(&str, &str)] = &[
        // ambiguous concat repeat (the bug fixed in dd589f7)
        (r"^.?a?.?$", "aba"),
        (r"^.?a?.?$", "abab"),
        (r"^[^x]?a?[^x]?$", "aba"),
        (r"^.?a?.?.?$", "abab"),
        (r"^.?a?.?$", "a"),
        (r"^.?a?.?$", ""),
        (r"^.?a?.?$", "ab"),
        (r"^.?a?.?$", "aa"),
        // `*` quantifier (unbounded, lo=0) as an edge
        (r"^a*b*a*$", "ababa"),
        (r"^a*b*a*$", ""),
        (r"^a*b*a*$", "aaa"),
        (r"^a*b*a*$", "bbb"),
        // exact `{2}` quantifier (bounded, mandatory) as an edge
        (r"^a{2}b?a{2}$", "aabaa"),
        (r"^a{2}b?a{2}$", "aaaa"),
        (r"^a{2}b?a{2}$", "aab"),
        // bounded range `{2,50}` as an edge
        (r"^a{2,50}b?a{2,50}$", "aaaabaaaab"),
        (r"^a{2,50}b?a{2,50}$", "aaaaa"),
        (r"^a{2,50}b?a{2,50}$", "aab"),
        // bounded range `{2,}` (unbounded upper) as an edge
        (r"^a{2,}b?a{2,}$", "aaabaaa"),
        (r"^a{2,}b?a{2,}$", "aa"),
        // bounded range `{0,5}` as a middle as well
        (r"^a{2,}b{0,5}a{2,}$", "aa"),
        (r"^a{2,}b{0,5}a{2,}$", "aaaa"),
        (r"^a{2,}b{0,5}a{2,}$", "aaaaa"),
        (r"^a{2,}b{0,5}a{2,}$", "aabbbbbaa"),
        (r"^a{2,}b{0,5}a{2,}$", "aabbbbbaaa"),
        (r"^a{2,}b{0,5}a{2,}$", "aaabbbbbaaa"),
        (r"^a{2,}b{0,5}a{2,}$", "aaabbbbbaa"),
        // bounded middle range, unbounded edge
        (r"^a+b{0,5}a+$", "aa"),
        (r"^a+b{0,5}a+$", "aaaaaaaa"),
        (r"^a+b{0,5}a+$", "aaabbbbbaaaaa"),
        // nested repeats
        (r"(?:x+)+", "xxx"),
        (r"(?:x+)+", ""),
        (r"(?:a+)+b", "aaab"),
        (r"(?:a+)+b", "aaa"),
        (r"(?:x*)*", "xxxxx"),
        (r"(?:x{2,5})+", "xxxxxxxxxx"),
        // keepout / trailing lookahead rewrites
        (r"ab\Kc", "abc"),
        (r"ab\Kc", "abx"),
        (r"a(?=b)", "ab"),
        (r"a(?=b)", "ac"),
        // backrefs and lookarounds (hard patterns)
        (r"(\w+) \1", "hello hello world"),
        (r"(\w+) \1", "no match here"),
        (r"(?<=foo)bar", "foobar"),
        (r"(?<=foo)bar", "bazbar"),
        // long haystack with rare match
        (
            r"(xyz)\1",
            &format!("{}{}", "abcdefghij".repeat(1000), "xyzxyz"),
        ),
        // long haystack with no match
        (r"(xyz)\1", &"abcdefghij".repeat(1000)),
    ];
    for (re, text) in cases {
        common::assert_optimize_same(re, text);
    }
}

#[test]
fn unicode_property_remapping_outside_char_class() {
    // Test \p{alnum} - should match alphanumeric characters
    assert_match(r"\p{alnum}", "a");
    assert_match(r"\p{alnum}", "1");
    assert_match(r"\p{alnum}", "š");
    assert_no_match(r"\p{alnum}", " ");
    assert_no_match(r"\p{alnum}", "_");
    assert_no_match(r"\p{alnum}", "-");

    // Test \p{blank} - should match space and tab
    assert_match(r"\p{blank}", " ");
    assert_match(r"\p{blank}", "\t");
    assert_no_match(r"\p{blank}", "a");
    assert_no_match(r"\p{blank}", "\n");
    assert_no_match(r"\p{blank}", "1");
    assert_no_match(r"\p{blank}", "_");
    assert_no_match(r"\p{blank}", "-");

    // Test \p{word} - should match word characters
    assert_match(r"\p{word}", "a");
    assert_match(r"\p{word}", "_");
    assert_match(r"\p{alnum}", "1");
    assert_match(r"\p{alnum}", "š");
    assert_no_match(r"\p{word}", " ");
    assert_no_match(r"\p{word}", "-");

    // Test non-remapped properties still work. L matches letters if unnegated.
    assert_match(r"\p{L}", "a");
    assert_match(r"\p{L}", "š");
    assert_no_match(r"\p{L}", "1");
    assert_no_match(r"\p{L}", "_");
    assert_no_match(r"\p{L}", "-");
    assert_no_match(r"\p{L}", " ");

    assert_no_match(r"\P{L}", "a");
    assert_no_match(r"\P{L}", "š");
    assert_match(r"\P{L}", "1");
    assert_match(r"\P{L}", " ");
    assert_match(r"\P{L}", "-");

    // Test \p{cntrl} - control characters (U+0000-U+001F, U+007F-U+009F)
    assert_match(r"\p{cntrl}", "\x00"); // NULL
    assert_match(r"\p{cntrl}", "\x1F"); // Unit Separator
    assert_match(r"\p{cntrl}", "\x7F"); // DEL
    assert_match(r"\p{cntrl}", "\u{0080}"); // Control character
    assert_match(r"\p{cntrl}", "\u{009F}"); // Control character
    assert_no_match(r"\p{cntrl}", "a");
    assert_no_match(r"\p{cntrl}", " ");
    assert_no_match(r"\p{cntrl}", "0");
    assert_no_match(r"\p{cntrl}", "\u{00A0}"); // Non-breaking space (not control)

    // Test \P{cntrl} - non-control characters
    assert_no_match(r"\P{cntrl}", "\x00");
    assert_no_match(r"\P{cntrl}", "\x1F");
    assert_no_match(r"\P{cntrl}", "\x7F");
    assert_match(r"\P{cntrl}", "a");
    assert_match(r"\P{cntrl}", " ");
    assert_match(r"\P{cntrl}", "0");
}

#[test]
fn unicode_property_remapping_inside_char_class() {
    // Test \p{alnum} - should match alphanumeric characters
    let alnum_pattern = r"[\p{alnum}]";
    assert_match(alnum_pattern, "a");
    assert_match(alnum_pattern, "1");
    assert_match(alnum_pattern, "š");
    assert_no_match(alnum_pattern, " ");
    assert_no_match(alnum_pattern, "]");

    // Test \p{blank} - should match space and tab
    let blank_pattern = r"[\p{blank}]";
    assert_match(blank_pattern, " ");
    assert_match(blank_pattern, "\t");
    assert_no_match(blank_pattern, "a");
    assert_no_match(blank_pattern, "\n");
    assert_no_match(blank_pattern, "]");

    let bang_dash_hash_blank_pattern = r"[!-#\p{blank}]";
    assert_match(bang_dash_hash_blank_pattern, "!");
    assert_match(bang_dash_hash_blank_pattern, " ");
    assert_match(bang_dash_hash_blank_pattern, "\t");
    assert_no_match(bang_dash_hash_blank_pattern, "a");

    // Test \p{word} - should match word characters
    let word_pattern = r"[\p{word}]";
    assert_match(word_pattern, "a");
    assert_match(word_pattern, "_");
    assert_no_match(word_pattern, " ");
    assert_no_match(word_pattern, "-");
    assert_no_match(word_pattern, "]");

    // Test non-remapped properties still work. L matches letters if unnegated.
    let l_pattern = r"[\p{L}]";
    assert_match(l_pattern, "a");
    assert_no_match(l_pattern, "1");
    assert_no_match(l_pattern, " ");

    let not_l_pattern = r"[\P{L}]";
    assert_no_match(not_l_pattern, "a");
    assert_match(not_l_pattern, "1");
    assert_match(not_l_pattern, " ");

    let slash_not_alnum_pattern = r"[/\P{alnum}]";
    assert_no_match(slash_not_alnum_pattern, "a");
    assert_match(slash_not_alnum_pattern, "/");

    // Test \p{cntrl}
    let cntrl_pattern = r"[\p{cntrl}]";
    assert_match(cntrl_pattern, "\x00");
    assert_match(cntrl_pattern, "\x7F");
    assert_no_match(cntrl_pattern, "a");

    let not_cntrl_pattern = r"[\P{cntrl}]";
    assert_match(not_cntrl_pattern, "a");
    assert_no_match(not_cntrl_pattern, "\x00");
}

#[test]
fn char_class_negated_property_as_only_item() {
    // Test negated properties as the first (and only) item in a char class

    // \P{alnum} as only content - should match non-alphanumeric characters
    let not_alnum_pattern = r"[\P{alnum}]";
    assert_no_match(not_alnum_pattern, "a");
    assert_no_match(not_alnum_pattern, "Z");
    assert_no_match(not_alnum_pattern, "š");
    assert_no_match(not_alnum_pattern, "0");
    assert_no_match(not_alnum_pattern, "9");
    assert_match(not_alnum_pattern, " ");
    assert_match(not_alnum_pattern, "!");
    assert_match(not_alnum_pattern, "-");
    assert_match(not_alnum_pattern, "_");

    // \P{blank} as only content - should match non-blank characters
    let not_blank_pattern = r"[\P{blank}]";
    assert_match(not_blank_pattern, "a");
    assert_match(not_blank_pattern, "!");
    assert_no_match(not_blank_pattern, " ");
    assert_no_match(not_blank_pattern, "\t");

    // \P{word} as only content - should match non-word characters
    let not_word_pattern = r"[\P{word}]";
    assert_no_match(not_word_pattern, "a");
    assert_no_match(not_word_pattern, "š");
    assert_no_match(not_word_pattern, "_");
    assert_no_match(not_word_pattern, "0");
    assert_match(not_word_pattern, " ");
    assert_match(not_word_pattern, "-");
}

#[test]
fn char_class_negated_property_after_range() {
    // Test negated properties after ranges

    // Range followed by negated property
    let a_z_not_alnum_pattern = r"[a-z\P{alnum}]";
    assert_match(a_z_not_alnum_pattern, "a");
    assert_match(a_z_not_alnum_pattern, "z");
    assert_match(a_z_not_alnum_pattern, "!"); // non-alphanumeric
    assert_no_match(a_z_not_alnum_pattern, "A");
    assert_no_match(a_z_not_alnum_pattern, "0");

    // Another test
    let zero_nine_not_blank_pattern = r"[0-9\P{blank}]";
    assert_match(zero_nine_not_blank_pattern, "5");
    assert_match(zero_nine_not_blank_pattern, "a"); // non-blank
    assert_no_match(zero_nine_not_blank_pattern, " ");
    assert_no_match(zero_nine_not_blank_pattern, "\t");
}

#[test]
fn char_class_negated_property_after_intersection() {
    // Test negated properties after && operator

    // \w intersected with negated blank - should match word chars as usual
    let word_and_not_blank_pattern = r"[\w&&\P{blank}]";
    assert_match(word_and_not_blank_pattern, "a");
    assert_match(word_and_not_blank_pattern, "š");
    assert_match(word_and_not_blank_pattern, "0");
    assert_match(word_and_not_blank_pattern, "_");
    assert_no_match(word_and_not_blank_pattern, " ");
    assert_no_match(word_and_not_blank_pattern, "\t");
    assert_no_match(word_and_not_blank_pattern, "-");
}

#[test]
fn char_class_negated_in_negated_class() {
    // Test negated properties in a negated char class
    // [^\P{alnum}] should match alphanumeric (double negation)

    let not_not_alnum_pattern = r"[^\P{alnum}]";
    assert_match(not_not_alnum_pattern, "a");
    assert_match(not_not_alnum_pattern, "š");
    assert_match(not_not_alnum_pattern, "Z");
    assert_match(not_not_alnum_pattern, "0");
    assert_match(not_not_alnum_pattern, "9");
    assert_no_match(not_not_alnum_pattern, " ");
    assert_no_match(not_not_alnum_pattern, "!");
    assert_no_match(not_not_alnum_pattern, "_");

    // [^\P{word}] should match word characters
    let not_not_word_pattern = r"[^\P{word}]";
    assert_match(not_not_word_pattern, "a");
    assert_match(not_not_word_pattern, "š");
    assert_match(not_not_word_pattern, "_");
    assert_match(not_not_word_pattern, "0");
    assert_no_match(not_not_word_pattern, " ");
    assert_no_match(not_not_word_pattern, "-");
}

#[test]
fn char_class_negated_property_mixed() {
    // Test various combinations

    // Multiple items with negated property in the middle
    let mixed_pattern = r"[a-z0-9\P{blank}_\n]";
    assert_match(mixed_pattern, "a");
    assert_match(mixed_pattern, "5");
    assert_match(mixed_pattern, "_");
    assert_match(mixed_pattern, "!"); // non-blank
    assert_match(mixed_pattern, "A"); // non-blank (even though not in a-z or 0-9)
    assert_match(mixed_pattern, "š"); // non-blank (even though not in a-z or 0-9)
    assert_no_match(mixed_pattern, " "); // blank
    assert_no_match(mixed_pattern, "\t"); // blank

    // Multiple negated properties
    // [\P{alnum}\P{blank}] - matches non-alphanumeric intersected with non-blank
    let not_alnum_and_not_blank_pattern = r"[\P{alnum}\P{blank}]";
    assert_match(not_alnum_and_not_blank_pattern, "!");
    assert_match(not_alnum_and_not_blank_pattern, "-");
    assert_match(not_alnum_and_not_blank_pattern, "_");
    assert_no_match(not_alnum_and_not_blank_pattern, "a");
    assert_no_match(not_alnum_and_not_blank_pattern, "š");
    assert_no_match(not_alnum_and_not_blank_pattern, "0");
    assert_no_match(not_alnum_and_not_blank_pattern, " "); // blank
    assert_no_match(not_alnum_and_not_blank_pattern, "\t"); // blank
}

#[cfg_attr(feature = "track_caller", track_caller)]
fn match_text(re: &str, text: &str) -> bool {
    let regex = common::regex(re);
    let result = regex.is_match(text);
    assert!(
        result.is_ok(),
        "Expected match to succeed, but was {:?}",
        result
    );
    result.unwrap()
}

#[test]
fn unicode_property_graph() {
    // Test \p{graph} - graphical/visible characters (not whitespace, control, unassigned, surrogate)
    assert_match(r"\p{graph}", "a");
    assert_match(r"\p{graph}", "Z");
    assert_match(r"\p{graph}", "0");
    assert_match(r"\p{graph}", "!");
    assert_match(r"\p{graph}", "š");
    assert_no_match(r"\p{graph}", " ");
    assert_no_match(r"\p{graph}", "\t");
    assert_no_match(r"\p{graph}", "\n");
    assert_no_match(r"\p{graph}", "\x00"); // control character
    assert_no_match(r"\p{graph}", "\x7F"); // control character

    // Test \P{graph} - non-graphical characters
    assert_no_match(r"\P{graph}", "a");
    assert_no_match(r"\P{graph}", "0");
    assert_match(r"\P{graph}", " ");
    assert_match(r"\P{graph}", "\t");
    assert_match(r"\P{graph}", "\n");
    assert_match(r"\P{graph}", "\x00");

    // Test in character class
    assert_match(r"[\p{graph}]", "a");
    assert_match(r"[\p{graph}]", "!");
    assert_no_match(r"[\p{graph}]", " ");

    assert_match(r"[\P{graph}]", " ");
    assert_no_match(r"[\P{graph}]", "a");

    // Test combining graph with other characters in a class
    assert_match(r"[\p{graph}0-9]", "a");
    assert_match(r"[\p{graph}0-9]", "5");
    assert_no_match(r"[\p{graph}0-9]", " ");
}

#[test]
fn unicode_property_print() {
    // Test \p{print} - printable characters (graph + space separators)
    assert_match(r"\p{print}", "a");
    assert_match(r"\p{print}", "Z");
    assert_match(r"\p{print}", "0");
    assert_match(r"\p{print}", "!");
    assert_match(r"\p{print}", "š");
    assert_match(r"\p{print}", " "); // space separator
    assert_no_match(r"\p{print}", "\t"); // tab is not a space separator
    assert_no_match(r"\p{print}", "\n");
    assert_no_match(r"\p{print}", "\x00"); // control character
    assert_no_match(r"\p{print}", "\x7F"); // control character

    // Test \P{print} - non-printable characters
    assert_no_match(r"\P{print}", "a");
    assert_no_match(r"\P{print}", "0");
    assert_no_match(r"\P{print}", " "); // space is printable
    assert_match(r"\P{print}", "\t");
    assert_match(r"\P{print}", "\n");
    assert_match(r"\P{print}", "\x00");

    // Test in character class
    assert_match(r"[\p{print}]", "a");
    assert_match(r"[\p{print}]", " ");
    assert_no_match(r"[\p{print}]", "\t");

    assert_match(r"[\P{print}]", "\t");
    assert_no_match(r"[\P{print}]", "a");

    // Test combining print with other characters in a class
    assert_match(r"[\p{print}A-Z]", "a");
    assert_match(r"[\p{print}A-Z]", "A");
    assert_match(r"[\p{print}A-Z]", " ");
    assert_no_match(r"[\p{print}A-Z]", "\t");
}

#[test]
fn unicode_property_cntrl_graph_print_combined() {
    // Test combinations to ensure they work as expected

    // Test that each property works individually in character classes
    assert_match(r"[\p{cntrl}]", "\x00"); // cntrl
    assert_match(r"[\p{graph}]", "a"); // graph
    assert_match(r"[\p{print}]", " "); // print

    // Verify that cntrl and graph are distinct
    assert_match(r"\p{cntrl}", "\x00");
    assert_no_match(r"\p{graph}", "\x00");

    // Verify that graph is a subset of print
    assert_match(r"\p{graph}", "a");
    assert_match(r"\p{print}", "a");

    // Space is in print but not graph
    assert_no_match(r"\p{graph}", " ");
    assert_match(r"\p{print}", " ");

    // Test that cntrl and graph can be combined in a character class
    // This is tricky because graph is a negated class
    // We expect: matches cntrl OR graph, but not space
    assert_match(r"[\p{cntrl}\x21-\x7E]", "\x00"); // control char
    assert_match(r"[\p{cntrl}\x21-\x7E]", "a"); // visible ASCII
    assert_no_match(r"[\p{cntrl}\x21-\x7E]", " "); // space (not in cntrl or \x21-\x7E)
}

#[test]
fn test_basic_subroutine() {
    common::assert_is_match(r"^(a)\g<1>$", "aa");
    common::assert_no_match(r"^(a)\g<1>$", "ab");
    common::assert_no_match(r"^(a)\g<1>$", "aab");

    // Named group subroutine
    common::assert_is_match(r"(?<name>ab)\g<name>", "abab");
    common::assert_no_match(r"(?<name>ab)\g<name>", "abcd");
}

#[test]
fn test_recursive_subroutine() {
    let balanced_parens = r"^(?<foo>a|\(\g<foo>\))$";
    common::assert_is_match(balanced_parens, "a");
    common::assert_is_match(balanced_parens, "(a)");
    common::assert_is_match(balanced_parens, "(((((a)))))");
    common::assert_no_match(balanced_parens, "(a");
    common::assert_no_match(balanced_parens, "((a)");
}

#[test]
fn mutually_recursive_depth_is_counted_per_group() {
    let re = common::regex(r"^(?<x>a|x\g<y>)(?<y>b|y\g<x>){0}$");
    assert!(re.is_match(&format!("{}a", "xy".repeat(19))).unwrap());
    assert!(!re.is_match(&format!("{}a", "xy".repeat(20))).unwrap());
}

#[test]
fn recursive_calls_restore_repeat_counters_and_return_addresses() {
    // The first leaf must backtrack from a to aa after returning. Each
    // enclosing pair still needs to finish its own two iterations.
    let pattern = r"^(?<pair>a|aa|\(\g<pair>{2}\))$";
    common::assert_is_match(pattern, "(((aaa)a)a)");
    common::assert_no_match(pattern, "(((aaa))a)");
}

#[test]
fn test_forward_reference_subroutine() {
    // Forward reference: subroutine call before group definition
    assert_match(r"\g<1>(a)", "aa");
    assert_match(r"\g<name>(?<name>a)", "aa");
}

#[test]
fn test_forward_refrence_subroutine_zero_repetition_capture_group() {
    // This has a forward reference to group n, which is defined as . with {0} repetition
    assert_match(r"\g<n>(?<n>.){0}", "X");
}

#[test]
fn absent_repeater_with_hard_inner_backref() {
    // Hard absent repeater: (?~\1) where \1 is a backreference.
    // The pattern matches: capture 1+ backticks, then absent-repeat while those backticks
    // are absent, then match those backticks again as the closing delimiter.
    assert_match(r"(`+)(?~\1)\1", "```code```");
    assert_match(r"(`+)(?~\1)\1", "``code``");
    assert_match(r"(`+)(?~\1)\1", "`code`");
    // Require at least 3 backticks: "```abc```" matches, "```code``" has no 3-backtick close.
    assert_match(r"^(`{3,})(?~\1)\1$", "```abc```");
    assert_no_match(r"^(`{3,})(?~\1)\1$", "```code``");
    // Just backticks alone without a body cannot form a valid open+close fence
    assert_no_match(r"^(`{3,})(?~\1)\1$", "```");
    // A 4-backtick fence can contain 3-backtick sequences
    assert_match(r"^(`{3,})(?~\1)\1$", "````has ``` inside````");
}

#[test]
fn absent_repeater_with_lookahead_inner() {
    // Hard absent repeater: (?~(?=end)) where the inner is a lookahead (hard).
    // This matches everything until "end" appears.
    assert_match(r"(?~(?=end))end", "endend");
    assert_match(r"(?~(?=end))end", "abcend");
    assert_no_match(r"^(?~(?=end))$", "abcend");
}

#[test]
fn test_define_group_subroutine_call() {
    // Basic DEFINE block: the definition does not match, the subroutine call does
    assert_match(r"(?(DEFINE)(?<word>\w+))\g<word>", "hello");
    assert_no_match(r"^(?(DEFINE)(?<word>\w+))\g<word>$", "hello world");
}

#[test]
fn test_define_group_multiple_definitions() {
    // DEFINE block with multiple named groups used as subroutines
    let pattern =
        r"^(?(DEFINE)(?<year>\d{4})(?<month>\d{2})(?<day>\d{2}))\g<year>-\g<month>-\g<day>$";
    assert_match(pattern, "2024-03-17");
    assert_no_match(pattern, "1-2-3");
}

#[test]
fn test_define_group_does_not_consume_input() {
    // The DEFINE block itself must not consume any input; only the subroutine call does
    let pattern = r"^(?(DEFINE)(?<digit>\d)ignored_literal)X\g<digit>Y$";
    assert_match(pattern, "X5Y");
    assert_no_match(pattern, "X Y");
    assert_no_match(pattern, "X8ignored_literalY");
}

#[test]
fn test_unrestricted_group_names() {
    // Hyphenated group names
    assert_match(r"(?<foo-bar>a)b", "ab");
    assert_match(r"(?'foo-bar'a)b", "ab");
    assert_match(r"(?P<foo-bar>a)b", "ab");

    // CSS-style names
    assert_match(r"(?<data-value-1>\d+)", "42");

    // Special characters in names
    assert_match(r"(?<#tag>\w+)", "hello");
    assert_match(r"(?<hello!>\w+)", "world");
}

#[test]
fn test_subroutine_calls_with_unrestricted_names() {
    // Subroutine call with hyphenated name via \g<>
    assert_match(r"(?<foo-bar>a)\g<foo-bar>", "aa");
    assert_no_match(r"(?<foo-bar>a)\g<foo-bar>", "ab");

    // Subroutine call with hyphenated name via \g''
    assert_match(r"(?<foo-bar>a)\g'foo-bar'", "aa");

    // Subroutine call with hyphenated name via (?P>)
    assert_match(r"(?<foo-bar>a)(?P>foo-bar)", "aa");
    assert_no_match(r"(?<foo-bar>a)(?P>foo-bar)", "ab");

    // Forward reference with hyphenated name
    assert_match(r"\g<foo-bar>(?<foo-bar>a)", "aa");

    // Recursive subroutine with hyphenated name
    let balanced = r"^(?<my-group>a|\(\g<my-group>\))$";
    assert_match(balanced, "a");
    assert_match(balanced, "(a)");
    assert_match(balanced, "((a))");
    assert_no_match(balanced, "(a");
}

/// A single character class sitting next to a "fancy" feature is compiled to the
/// native single-character-class instruction (`Insn::CharClass`) rather than a
/// delegated regex-automata engine. These cases verify it still matches exactly
/// what the engine would, in both str (Unicode) and ASCII bytes modes. The
/// leading look-behind forces the class through the backtracking VM (a trailing
/// look-ahead would be optimized away).
#[test]
fn native_char_class_matches_like_engine() {
    // Builtin classes.
    common::assert_is_match(r"(?<=a)\d", "a5");
    common::assert_no_match(r"(?<=a)\d", "ab");
    common::assert_is_match(r"(?<=a)\w", "a_");
    common::assert_no_match(r"(?<=a)\w", "a-");

    // Explicit ranges, including multiple ranges in one class.
    common::assert_is_match(r"(?<=a)[xyz]", "ay");
    common::assert_no_match(r"(?<=a)[xyz]", "aw");
    common::assert_is_match(r"(?<=a)[a-f0-9]", "a3");
    common::assert_no_match(r"(?<=a)[a-f0-9]", "ag");

    // Negated class.
    common::assert_is_match(r"(?<=a)[^0-9]", "ab");
    common::assert_no_match(r"(?<=a)[^0-9]", "a5");

    // Case-insensitive class (ASCII case folding applies in both modes).
    common::assert_is_match(r"(?<=a)(?i:[p-t])", "aR");
    common::assert_no_match(r"(?<=a)(?i:[p-t])", "aZ");
}

/// The native codepoint matcher must decode multi-byte UTF-8 in Unicode (str)
/// mode. ASCII bytes mode is covered by `assert_is_match` above for ASCII inputs.
#[test]
fn native_char_class_matches_multibyte_unicode() {
    // `\w` is Unicode-aware in str mode, so it matches non-ASCII letters.
    let re = fancy_regex::Regex::new(r"(?<=a)\w").unwrap();
    assert!(re.is_match("aé").unwrap());
    assert!(re.is_match("añ").unwrap());
    assert!(!re.is_match("a.").unwrap());

    // Case-insensitive Unicode folding (ſ folds to s).
    let re = fancy_regex::Regex::new(r"(?<=a)(?i:s)").unwrap();
    assert!(re.is_match("a\u{17F}").unwrap());

    // Negated class still consumes exactly one (multi-byte) codepoint.
    let re = fancy_regex::Regex::new(r"(?<=a)[^\d]").unwrap();
    assert!(re.is_match("aé").unwrap());
}

#[test]
fn native_class_seq_matches_literals_classes_repeats_and_anchors() {
    // A successful hard lookahead forces each easy suffix through the VM. The
    // suffix shapes below are all handled by ClassSeq rather than Delegate.
    common::assert_is_match(r"(?=.)[^\w]return", "#return");
    common::assert_no_match(r"(?=.)[^\w]return", "areturn");

    common::assert_is_match(r"(?=.)\s*=", "  =");
    common::assert_no_match(r"(?=.)\s*=", "  x");

    common::assert_is_match(r"(?=.)^abc$", "abc");
    common::assert_no_match(r"(?=.)^abc$", "xabc");
    common::assert_is_match(r"(?m)(?=.)^[a-z]+$", "0\nabc\n1");

    let unicode = fancy_regex::Regex::new(r"(?=.)\p{Greek}+x").unwrap();
    assert!(unicode.is_match("αβx").unwrap());
    assert!(!unicode.is_match("αβy").unwrap());

    let m = fancy_regex::Regex::new(r"(?=.)x\s*?")
        .unwrap()
        .find("x   ")
        .unwrap()
        .unwrap();
    assert_eq!(m.as_str(), "x");
}

#[test]
fn ambiguous_concat_repeat_optimization_not_more_permissive() {
    // \w*\.?\w+ requires at least one word character (from \w+).
    // After optimization to (?:\w*\.{1})?\w+, it must not match an empty string.
    common::assert_is_match(r"\w*\.?\w+", "a");
    common::assert_is_match(r"\w*\.?\w+", "ab");
    common::assert_is_match(r"\w*\.?\w+", "a.b");
    common::assert_no_match(r"^\w*\.?\w+$", "");
    common::assert_no_match(r"^\w*\.?\w+$", ".");

    // \w+\.?\w* requires at least one word character (from \w+).
    // After optimization to \w+(?:\.{1}\w*)?, it must not match an empty string.
    common::assert_is_match(r"\w+\.?\w*", "a");
    common::assert_is_match(r"\w+\.?\w*", "ab");
    common::assert_is_match(r"\w+\.?\w*", "a.b");
    common::assert_no_match(r"^\w+\.?\w*$", "");
    common::assert_no_match(r"^\w+\.?\w*$", ".");

    // \s+\w?\s* requires at least one whitespace character (from \s+).
    // After optimization to \s+(?:\w{1}\s*)?, it must not match an empty string.
    common::assert_is_match(r"\s+\w?\s*", " ");
    common::assert_is_match(r"\s+\w?\s*", " a ");
    common::assert_no_match(r"^\s+\w?\s*$", "");
    common::assert_no_match(r"^\s+\w?\s*$", "a");
}

#[test]
fn ambiguous_concat_repeats_preserve_combined_minimum() {
    // Two unbounded repeats of the same atom around an optional separator must
    // still satisfy the combined minimum of both repeats when the separator is
    // absent.
    common::assert_no_match(r"^a+b?a+$", "a");
    common::assert_no_match(r"a+b?a+", "a");
    common::assert_is_match(r"^a+b?a+$", "aa");
    common::assert_is_match(r"^a+b?a+$", "aba");
    common::assert_is_match(r"^a+b?a+$", "aabaa");
    common::assert_is_match(r"^a+b?a+$", "aaaa");
    common::assert_no_match(r"^a+b?a+$", "baa");

    common::assert_no_match(r"^-+a?-+$", "-");
    common::assert_is_match(r"^-+a?-+$", "--");
    common::assert_is_match(r"^-+a?-+$", "-a-");

    // Also applies when the pattern uses "fancy" features.
    common::assert_no_match(r"^(?!x)a+b?a+$", "a");
    common::assert_is_match(r"^(?!x)a+b?a+$", "aa");
}

#[test]
fn casei_literal_in_hard_pattern() {
    // Lookbehind forces these onto the VM, where casei literals are matched
    // by the native LitCasei instruction. Semantics must equal a delegated
    // (?i) literal: Unicode simple case folding.
    common::assert_is_match(r"(?<=x)(?i)kelvin", "xKELVIN");
    common::assert_is_match(r"(?<=x)(?i)KELVIN", "xkelvin");
    common::assert_no_match(r"(?<=x)(?i)kelvin", "xKELVIM");

    // Mixed casei and case-sensitive chars in one literal batch
    common::assert_is_match(r"(?<=x)(?i:ab)cd", "xABcd");
    common::assert_no_match(r"(?<=x)(?i:ab)cd", "xABCD");

    // Unicode folding applies in str mode only (the shared both-modes helpers
    // also run in ASCII bytes mode, where (?i) folds ASCII only).

    // Cyrillic folding
    assert!(match_text(r"(?<=x)(?i)привет", "xПРИВЕТ"));
    assert!(match_text(r"(?<=x)(?i)ПРИВЕТ", "xпривет"));

    // Width-changing fold variants: U+212A KELVIN SIGN (3 bytes) matches
    // literal `k` (1 byte), and U+017F LATIN SMALL LETTER LONG S matches `s`.
    assert!(match_text(r"(?<=x)(?i)k", "x\u{212A}"));
    assert!(match_text(r"(?<=x)(?i)s", "x\u{17F}"));

    assert!(match_text(r"(?<=ß)ß", "ßß"));
}

#[test]
fn casei_width_changing_fold_in_lookbehind() {
    // Fancy-regex uses Unicode simple case folding, which preserves codepoint
    // width: each codepoint in the fold class is exactly 1 codepoint. The
    // GoBack instruction in lookbehinds steps back by codepoint count, so it
    // is correct for all case-insensitive literals that fancy-regex supports.
    //
    // These verify lookbehind works when the matched text has a different UTF-8
    // byte length than the pattern literal, even though the codepoint count
    // is the same.
    assert!(match_text(r"(?<=x)(?i)k", "x\u{212A}")); // KELVIN SIGN (3 bytes) matches `k` (1 byte)
    assert!(match_text(r"(?<=x)(?i)s", "x\u{17F}")); // LONG S (2 bytes) matches `s` (1 byte)
}

#[test]
fn casei_width_changing_fold() {
    // currently fancy-regex doesn't support full Unicode case folding. This test would need to change when it does
    let re = regex::Regex::new("(?i:ß)").unwrap();
    if re.is_match("SS") {
        assert!(match_text(r"(?i)(ß)\1", "ßss"));
        assert!(match_text(r"(?i)(ss)\1", "ssß"));
        assert!(match_text(r"(?<=ß)x", "ssx"));
    } else {
        assert!(!match_text(r"(?i)(ß)\1", "ßss"));
        assert!(!match_text(r"(?i)(ss)\1", "ssß"));
        assert!(!match_text(r"(?<=ß)x", "ssx"));
    }
}

#[test]
fn casei_keyword_alternation_in_hard_pattern() {
    let haystack = "if ABSENT then";
    let m = fancy_regex::Regex::new(r"(?<=\b)(?i)(abort|absent|zzz)(?<=\b)")
        .unwrap()
        .find(haystack)
        .unwrap()
        .unwrap();
    assert_eq!(&haystack[m.start()..m.end()], "ABSENT");
}

#[test]
fn leftmost_longest_default_behavior_unchanged() {
    let re = RegexBuilder::new(r"(a|ab)c").build().unwrap();
    assert_eq!(re.find("xabc").unwrap().unwrap().as_str(), "abc");
}

#[test]
fn lookahead_is_atomic() {
    // Once the lookahead has matched with its first alternative, the failing
    // backreference must not make it try the second one.
    assert_no_match(r"(?=x|(x))\1x", "xx");
    assert_no_match(r"(?=a|(?:(a)))\1a", "aa");
    assert_match(r"(?=(x)|x)\1x", "xx");
}

#[test]
fn lookbehind_is_atomic() {
    // As for the lookahead: `a` has matched, so `(.)` must not be tried
    assert_no_match(r"(?<=(a|(.)))\2", "aa");
    assert_no_match(r"(?<=(a)|(b)|(.))\3", "aa");
    assert_match(r"(?<=((.)|a))\2", "aa");
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn variable_length_lookbehind_tries_every_start() {
    // group 1 is `a` first, but only `ca` comes again
    assert_match(r"(?<=(.|ca))\1", "caca");
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn variable_lookbehind_leading_assertion() {
    for pattern in [
        r"x(?<=\b.{1,3})",
        r"x(?<=\b.{2,3})",
        r"x(?<=(?<= ).{1,3})",
        r"x(?<=\b.{1,2})",
        r"x(?<=(?=\w).{1,3})",
    ] {
        assert_match(pattern, "ab x");
    }
    assert_no_match(r"x(?<!\b.{1,3})", "ab x");
    assert_no_match(r"x(?<=\b.{2,3})", "abcdx");
    assert_match(r"x(?<!\b.{2,3})", "abcdx");
    assert_match(r"x(?<=\b.{1,3})", "αβ x");
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn variable_lookbehind_boundary_preserves_backtrack_budget() {
    let text = "a".repeat(1000) + "b";
    assert_match(r"(?<=\ba+)b", &text);
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn variable_lookbehind_quantified_boundary() {
    assert_match(r"x(?<=a\b{2}.{1,2})", "a x");
    assert_match(r"x(?<=\b{1}.{1,3})", "ab x");
}

#[cfg(feature = "variable-lookbehinds")]
#[test]
fn variable_lookbehind_quantified_conditional_boundary() {
    let pattern = r"(a)?x(?<=(?(1)\b|\B){1}.{1,3})";
    assert_match(pattern, "ax");
    assert_match(pattern, "ab x");
    assert_no_match(pattern, "x");
}
