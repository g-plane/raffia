use super::Parser;
use crate::{Parse, Spanned, ast::*, error::PResult, peek, tokenizer::Token};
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
            let first = input.parse::<InterpolableIdent<A>>()?;
            let mut span = first.span().clone();

            let mut idents = Vec::with_capacity_in(1, input.allocator.clone());
            idents.push(first);
            while matches!(
                peek!(input).token,
                Token::Ident(..) | Token::HashLBrace(..) | Token::AtLBraceVar(..)
            ) {
                idents.push(input.parse()?);
            }
            if let Some(last) = idents.last() {
                span.end = last.span().end;
            }
            Ok(FontFamilyName::Unquoted(UnquotedFontFamilyName {
                idents,
                span,
            }))
        }
    }
}
