use super::Parser;
use crate::{
    Parse,
    ast::*,
    bump,
    error::{Error, ErrorKind, PResult},
    expect, expect_without_trivias, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
};
use std::alloc::Allocator;

// https://www.w3.org/TR/css-cascade-5/#at-import
impl<'s, A> Parse<'s, A> for ImportPrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let href = if matches!(peek!(input).token, Token::Str(..) | Token::StrTemplate(..)) {
            input.parse().map(ImportPreludeHref::Str)?
        } else {
            input.parse().map(ImportPreludeHref::Url)?
        };
        let mut span = href.span().clone();

        let layer = if let Token::Ident(ident) = &peek!(input).token
            && ident.name().eq_ignore_ascii_case("layer")
        {
            let ident = input.parse::<Ident>()?;
            let layer = if let TokenWithSpan {
                token: Token::LParen(..),
                span,
            } = peek!(input)
                && span.start == ident.span.end
            {
                bump!(input);
                let mut args = Vec::with_capacity_in(1, input.allocator.clone());
                args.push(input.parse().map(ComponentValue::LayerName)?);
                let end = expect!(input, RParen).1.end;
                let span = Span {
                    start: ident.span.start,
                    end,
                };
                ImportPreludeLayer::WithName(Function {
                    name: FunctionName::Ident(InterpolableIdent::Literal(ident)),
                    args,
                    span,
                })
            } else {
                ImportPreludeLayer::Empty(ident)
            };
            span.end = layer.span().end;
            Some(layer)
        } else {
            None
        };

        let supports = input.try_parse(|parser| {
            let (ident, span) = expect!(parser, Ident);
            if !ident.name().eq_ignore_ascii_case("supports") {
                return Err(Error {
                    kind: ErrorKind::TryParseError,
                    span,
                });
            }

            expect_without_trivias!(parser, LParen);

            let kind = if let Ok(supports_condition) = parser.try_parse(SupportsCondition::parse) {
                ImportPreludeSupportsKind::SupportsCondition(supports_condition)
            } else {
                parser.parse().map(ImportPreludeSupportsKind::Declaration)?
            };
            let (_, Span { end, .. }) = expect!(parser, RParen);
            Ok(ImportPreludeSupports {
                kind,
                span: Span {
                    start: span.start,
                    end,
                },
            })
        });
        if let Ok(supports) = &supports {
            span.end = supports.span().end;
        }

        let media = if matches!(peek!(input).token, Token::Semicolon(..)) {
            None
        } else {
            let media = input.parse::<MediaQueryList<A>>()?;
            span.end = media.span.end;
            Some(media)
        };

        Ok(ImportPrelude {
            href,
            layer,
            supports: supports.ok(),
            media,
            span,
        })
    }
}
