use super::Parser;
use crate::{
    Parse,
    ast::*,
    bump,
    error::{Error, ErrorKind, PResult},
    expect, peek,
    pos::Span,
    tokenizer::{Token, TokenWithSpan},
};
use std::alloc::Allocator;

impl<'s, A> Parse<'s, A> for ScopeEnd<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let to_span = match bump!(input) {
            TokenWithSpan {
                token: Token::Ident(ident),
                span,
            } if ident.name().eq_ignore_ascii_case("to") => span,
            TokenWithSpan { span, .. } => {
                return Err(Error {
                    kind: ErrorKind::ExpectScopeTo,
                    span,
                });
            }
        };

        let (_, lparen_span) = expect!(input, LParen);
        let selector = input.parse()?;
        let (_, Span { end, .. }) = expect!(input, RParen);

        let span = Span {
            start: to_span.start,
            end,
        };
        Ok(ScopeEnd {
            to_span,
            lparen_span,
            selector,
            span,
        })
    }
}

// https://drafts.csswg.org/css-cascade-6/#scope-syntax
impl<'s, A> Parse<'s, A> for ScopePrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let start = if let Token::LParen(..) = peek!(input).token {
            Some(input.parse::<ScopeStart<A>>()?)
        } else {
            None
        };
        let end = if let Token::Ident(ident) = &peek!(input).token
            && ident.name().eq_ignore_ascii_case("to")
        {
            Some(input.parse::<ScopeEnd<A>>()?)
        } else {
            None
        };

        match (start, end) {
            (Some(start), Some(end)) => {
                let span = Span {
                    start: start.span.start,
                    end: end.span.end,
                };
                Ok(ScopePrelude::Both(ScopeStartWithEnd { start, end, span }))
            }
            (Some(start), None) => Ok(ScopePrelude::StartOnly(start)),
            (None, Some(end)) => Ok(ScopePrelude::EndOnly(end)),
            (None, None) => {
                use crate::{token::LParen, tokenizer::TokenSymbol};
                let TokenWithSpan { token, span } = bump!(input);
                Err(Error {
                    kind: ErrorKind::Unexpected(LParen::SYMBOL_TEXT, token.symbol()),
                    span,
                })
            }
        }
    }
}

impl<'s, A> Parse<'s, A> for ScopeStart<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, Span { start, .. }) = expect!(input, LParen);
        let selector = input.parse()?;
        let (_, Span { end, .. }) = expect!(input, RParen);

        Ok(ScopeStart {
            selector,
            span: Span { start, end },
        })
    }
}
