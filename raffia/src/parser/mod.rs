use self::state::ParserState;
use crate::{
    ParserOptions,
    config::Syntax,
    error::{Error, PResult},
    tokenizer::{
        Tokenizer,
        token::{Comment, TokenWithSpan},
    },
};
pub use builder::ParserBuilder;

mod at_rule;
mod builder;
mod convert;
mod less;
mod macros;
mod sass;
mod selector;
mod state;
mod stmt;
mod token_seq;
mod value;

pub trait Parse<'s>: Sized {
    fn parse(input: &mut Parser<'s>) -> PResult<Self>;
}

/// Create a parser with some source code, then parse it.
pub struct Parser<'s> {
    source: &'s str,
    syntax: Syntax,
    options: ParserOptions,
    tokenizer: Tokenizer<'s>,
    state: ParserState,
    recoverable_errors: Vec<Error>,
    cached_token: Option<TokenWithSpan<'s>>,
}

impl<'s> Parser<'s> {
    /// Create a parser with the given source code and specified syntax.
    /// If you need to control more options, please use [`ParserBuilder`].
    pub fn new(source: &'s str, syntax: Syntax) -> Self {
        let source = source.strip_prefix('\u{feff}').unwrap_or(source);
        Parser {
            source,
            syntax,
            options: Default::default(),
            tokenizer: Tokenizer::new(source, syntax),
            state: Default::default(),
            recoverable_errors: vec![],
            cached_token: None,
        }
    }

    /// Start to parse.
    pub fn parse<T>(&mut self) -> PResult<T>
    where
        T: Parse<'s>,
    {
        T::parse(self)
    }

    #[inline]
    /// Retrieve recoverable errors.
    pub fn recoverable_errors(&self) -> &[Error] {
        &self.recoverable_errors
    }

    #[inline]
    /// Retrieve comments.
    pub fn comments(&self) -> &[Comment<'s>] {
        &self.tokenizer.comments
    }

    fn try_parse<R, F: FnOnce(&mut Self) -> PResult<R>>(&mut self, f: F) -> PResult<R> {
        let tokenizer_state = self.tokenizer.state.clone();
        let comments_count = self.tokenizer.comments.len();
        let recoverable_errors_count = self.recoverable_errors.len();
        let cached_token = self.cached_token.clone();
        let result = f(self);
        if result.is_err() {
            self.tokenizer.state = tokenizer_state;
            self.tokenizer.comments.truncate(comments_count);
            self.recoverable_errors.truncate(recoverable_errors_count);
            self.cached_token = cached_token;
        }
        result
    }
}
