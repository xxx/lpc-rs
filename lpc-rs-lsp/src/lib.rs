//! Native binding to the LPC Tree-sitter grammar.

use tree_sitter_language::LanguageFn;

unsafe extern "C" {
    fn tree_sitter_lpc() -> *const ();
}

// SAFETY: The linked generated parser exports a static TSLanguage via this function.
pub const LANGUAGE: LanguageFn = unsafe { LanguageFn::from_raw(tree_sitter_lpc) };
