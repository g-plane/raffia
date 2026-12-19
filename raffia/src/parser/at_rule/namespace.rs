use super::Parser;
use crate::{Parse, Spanned, ast::*, error::PResult, peek, tokenizer::Token};
use std::alloc::Allocator;

// https://www.w3.org/TR/css-namespaces-3/#syntax
impl<'s, A> Parse<'s, A> for NamespacePrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let prefix = match &peek!(input).token {
            Token::Ident(ident) => {
                if ident.name().eq_ignore_ascii_case("url") {
                    None
                } else {
                    Some(InterpolableIdent::Literal(input.parse::<Ident>()?))
                }
            }
            Token::HashLBrace(..) | Token::AtLBraceVar(..) => {
                input.parse::<InterpolableIdent<A>>().map(Some)?
            }
            _ => None,
        };
        let uri = if matches!(peek!(input).token, Token::Str(..) | Token::StrTemplate(..)) {
            input.parse().map(NamespacePreludeUri::Str)?
        } else {
            input.parse().map(NamespacePreludeUri::Url)?
        };

        let mut span = uri.span().clone();
        if let Some(prefix) = &prefix {
            span.start = prefix.span().start;
        }
        Ok(NamespacePrelude { prefix, uri, span })
    }
}
