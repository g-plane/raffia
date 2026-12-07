use super::Parser;
use crate::{Parse, Spanned, ast::*, error::PResult, peek, tokenizer::Token};

// https://drafts.csswg.org/css-fonts/Overview.bs
impl<'cmt, 's: 'cmt> Parse<'cmt, 's> for FontFamilyName<'s> {
    fn parse(input: &mut Parser<'cmt, 's>) -> PResult<Self> {
        if matches!(peek!(input).token, Token::Str(..) | Token::StrTemplate(..)) {
            input.parse().map(FontFamilyName::Str)
        } else {
            let first = input.parse::<InterpolableIdent>()?;
            let mut span = first.span().clone();

            let mut idents = vec![first];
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
