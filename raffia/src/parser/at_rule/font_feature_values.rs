use super::Parser;
use crate::{Parse, ast::*, error::PResult, peek, tokenizer::Token};
use std::alloc::Allocator;

// https://drafts.csswg.org/css-fonts/Overview.bs
impl<'s, A> Parse<'s, A> for FontFamilyName<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if matches!(peek!(input).token, Token::Str(..) | Token::StrTemplate(..)) {
            input.parse().map(FontFamilyName::Str)
        } else {
            input.parse().map(FontFamilyName::Unquoted)
        }
    }
}
