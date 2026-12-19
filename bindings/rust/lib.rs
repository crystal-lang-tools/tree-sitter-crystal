//! This crate provides Crystal language support for the [tree-sitter][] parsing library.
//!
//! Typically, you will use the [LANGUAGE][] constant to add this language to a
//! tree-sitter [Parser][], and then use the parser to parse some code:
//!
//! ```
//! let code = r#"
//! "#;
//! let mut parser = tree_sitter::Parser::new();
//! let language = tree_sitter_crystal::LANGUAGE;
//! parser
//!     .set_language(&language.into())
//!     .expect("Error loading Crystal parser");
//! let tree = parser.parse(code, None).unwrap();
//! assert!(!tree.root_node().has_error());
//! ```
//!
//! [Parser]: https://docs.rs/tree-sitter/*/tree_sitter/struct.Parser.html
//! [tree-sitter]: https://tree-sitter.github.io/

use tree_sitter_language::LanguageFn;

extern "C" {
    fn tree_sitter_crystal() -> *const ();
}

/// The tree-sitter [`LanguageFn`][LanguageFn] for this grammar.
///
/// [LanguageFn]: https://docs.rs/tree-sitter-language/*/tree_sitter_language/struct.LanguageFn.html
pub const LANGUAGE: LanguageFn = unsafe { LanguageFn::from_raw(tree_sitter_crystal) };

/// The content of the [`node-types.json`][] file for this grammar.
///
/// [`node-types.json`]: https://tree-sitter.github.io/tree-sitter/using-parsers#static-node-types
pub const NODE_TYPES: &str = include_str!("../../src/node-types.json");

// NOTE: uncomment these to include any queries that this grammar contains:

// pub const HIGHLIGHTS_QUERY: &str = include_str!("../../queries/highlights.scm");
// pub const INJECTIONS_QUERY: &str = include_str!("../../queries/injections.scm");
// pub const LOCALS_QUERY: &str = include_str!("../../queries/locals.scm");
// pub const TAGS_QUERY: &str = include_str!("../../queries/tags.scm");

#[cfg(test)]
mod tests {
    #[test]
    fn test_can_load_grammar() {
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&super::LANGUAGE.into())
            .expect("Error loading Crystal parser");
    }

    // Whether a statement continues after a heredoc depends on the line
    // after its terminator. An incremental reparse must not keep the old
    // decision.
    #[test]
    fn continuations_after_a_heredoc_reparse_like_a_fresh_parse() {
        for text in [
            "x = <<-SQL\n  S\n  SQL\n\ny\n",
            "x = foo(<<-SQL, <<-SQL)\n  S\n  SQL\n S\n SQL\n\ny\n",
            "x = foo(<<-A, <<-'B')\nB\nA\nA\nB\n\ny\n",
            "x = <<-A\nhello\nA\n# comment\n\ny\n",
            "x = <<-A\n#{<<-B}\nA\nB\nA\n\ny\n",
        ] {
            check_continuation(text);
        }
    }

    fn check_continuation(text: &str) {
        use tree_sitter::{InputEdit, Point};
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        assert!(!parser.parse(text, None).unwrap().root_node().has_error());
        let at = text.rfind("\ny\n").unwrap();
        let point = |s: &str, byte: usize| {
            let before = &s[..byte];
            let row = before.matches('\n').count();
            Point::new(row, byte - before.rfind('\n').map_or(0, |i| i + 1))
        };
        for insert in [".abs", "  .strip", ": X", "# note"] {
            let edited = format!("{}{insert}{}", &text[..at], &text[at..]);
            for (old, new, start, old_end, new_end) in [
                (text, edited.as_str(), at, at, at + insert.len()),
                (edited.as_str(), text, at, at + insert.len(), at),
            ] {
                let mut tree = parser.parse(old, None).unwrap();
                tree.edit(&InputEdit {
                    start_byte: start,
                    old_end_byte: old_end,
                    new_end_byte: new_end,
                    start_position: point(old, start),
                    old_end_position: point(old, old_end),
                    new_end_position: point(new, new_end),
                });
                let incremental = parser.parse(new, Some(&tree)).unwrap();
                let fresh = parser.parse(new, None).unwrap();
                assert_eq!(
                    incremental.root_node().to_sexp(),
                    fresh.root_node().to_sexp(),
                    "{insert:?} in {text:?}"
                );
            }
        }
    }
}
