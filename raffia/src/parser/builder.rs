use super::Parser;
use crate::{ParserOptions, Syntax, tokenizer::Tokenizer};
use std::alloc::{Allocator, Global};

/// Parser builder is for building a parser while allowing us
/// to control advanced behaviors.
///
/// Unlike [`Parser`], syntax isn't required when creating a parser builder,
/// and the default syntax will be CSS. If you need to parse with another syntax,
/// use the [`syntax`](ParserBuilder::syntax) to modify it.
pub struct ParserBuilder<'s, A = Global>
where
    A: Allocator,
{
    source: &'s str,
    syntax: Syntax,
    options: ParserOptions,
    allocator: A,
}

impl<'s> ParserBuilder<'s> {
    #[inline]
    /// Create a parser builder from given source code.
    pub fn new(source: &'s str) -> Self {
        ParserBuilder::new_in(source, Global)
    }
}

impl<'s, A> ParserBuilder<'s, A>
where
    A: Allocator + Clone,
{
    #[inline]
    /// Create a parser builder from given source code with specific allocator.
    pub fn new_in(source: &'s str, allocator: A) -> ParserBuilder<'s, A> {
        let source = source.strip_prefix('\u{feff}').unwrap_or(source);
        ParserBuilder {
            source,
            syntax: Syntax::default(),
            options: Default::default(),
            allocator,
        }
    }

    #[inline]
    /// Specify the syntax for parsing.
    pub fn syntax(mut self, syntax: Syntax) -> Self {
        self.syntax = syntax;
        self
    }

    #[inline]
    /// Customize parser options.
    pub fn options(mut self, options: ParserOptions) -> Self {
        self.options = options;
        self
    }

    #[inline]
    /// Build a parser.
    pub fn build(self) -> Parser<'s, A> {
        Parser {
            source: self.source,
            syntax: self.syntax,
            options: self.options,
            allocator: self.allocator.clone(),
            tokenizer: Tokenizer::new(self.source, self.syntax, self.allocator.clone()),
            state: Default::default(),
            recoverable_errors: Vec::new_in(self.allocator),
            cached_token: None,
        }
    }
}
