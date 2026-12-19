use super::Parser;
use crate::{
    Parse,
    ast::*,
    error::PResult,
    peek,
    pos::{Span, Spanned},
    tokenizer::Token,
};
use std::alloc::Allocator;

// https://www.w3.org/TR/mediaqueries-5/#custom-mq
impl<'s, A> Parse<'s, A> for CustomMedia<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let name = input.parse_dashed_ident()?;
        let value = input.parse::<CustomMediaValue<A>>()?;
        let span = Span {
            start: name.span().start,
            end: value.span().end,
        };
        Ok(CustomMedia { name, value, span })
    }
}

impl<'s, A> Parse<'s, A> for CustomMediaValue<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Token::Ident(ident) = &peek!(input).token {
            let name = ident.name();
            if name.eq_ignore_ascii_case("true") {
                input.parse().map(CustomMediaValue::True)
            } else if name.eq_ignore_ascii_case("false") {
                input.parse().map(CustomMediaValue::False)
            } else {
                input.parse().map(CustomMediaValue::MediaQueryList)
            }
        } else {
            input.parse().map(CustomMediaValue::MediaQueryList)
        }
    }
}
