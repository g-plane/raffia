use super::Parser;
use crate::{
    Parse,
    ast::*,
    bump, eat,
    error::{Error, PResult},
    peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
    util,
};
use std::alloc::Allocator;

// https://drafts.csswg.org/css-cascade-5/#layering
impl<'s, A> Parse<'s, A> for LayerNames<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let first = input.parse::<LayerName<A>>()?;
        let mut span = first.span.clone();

        let mut names = Vec::with_capacity_in(1, input.allocator.clone());
        names.push(first);
        let mut comma_spans = Vec::new_in(input.allocator.clone());
        while let Some((_, comma_span)) = eat!(input, Comma) {
            comma_spans.push(comma_span);
            names.push(input.parse()?);
        }

        if let Some(last) = names.last() {
            span.end = last.span.end;
        }
        Ok(LayerNames {
            names,
            comma_spans,
            span,
        })
    }
}

// https://drafts.csswg.org/css-cascade-5/#layer-names
impl<'s, A> Parse<'s, A> for LayerName<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let first = input.parse::<InterpolableIdent<A>>()?;
        let start = first.span().start;
        let mut end = first.span().end;

        let mut idents = Vec::with_capacity_in(1, input.allocator.clone());
        idents.push(first);
        while let TokenWithSpan {
            token: Token::Dot(..),
            span,
        } = peek!(input)
        {
            if span.start == end {
                let span = bump!(input).span;
                let ident = input.parse::<InterpolableIdent<A>>()?;
                util::assert_no_trivias(&span, ident.span())?;
                end = ident.span().end;
                idents.push(ident);
            } else {
                break;
            }
        }

        let invalid_ident = idents.iter().find(|ident| match &ident {
            InterpolableIdent::Literal(ident) => util::is_css_wide_keyword(&ident.name),
            _ => false,
        });
        if let Some(invalid_ident) = invalid_ident {
            input.recoverable_errors.push(Error {
                kind: crate::error::ErrorKind::CSSWideKeywordDisallowed,
                span: invalid_ident.span().clone(),
            });
        }

        let span = Span { start, end };
        Ok(LayerName { idents, span })
    }
}
