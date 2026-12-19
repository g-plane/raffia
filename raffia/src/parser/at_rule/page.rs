use super::Parser;
use crate::{
    Parse,
    ast::*,
    eat,
    error::PResult,
    expect, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
    util,
};
use std::alloc::Allocator;

// https://www.w3.org/TR/css-page-3/#syntax-page-selector
impl<'s, A> Parse<'s, A> for PageSelector<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let mut name = None;
        let mut pseudo = Vec::new_in(input.allocator.clone());
        let start;
        let mut end;

        if let Token::Colon(..) = &peek!(input).token {
            let first = input.parse::<PseudoPage<A>>()?;
            start = first.span.start;
            end = first.span.end;
            pseudo.push(first);
        } else {
            let ident = input.parse::<InterpolableIdent<A>>()?;
            let ident_span = ident.span();
            start = ident_span.start;
            end = ident_span.end;
            name = Some(ident)
        }

        loop {
            if let TokenWithSpan {
                token: Token::Colon(..),
                span,
            } = peek!(input)
                && span.start == end
            {
                let item = input.parse::<PseudoPage<A>>()?;
                end = item.span.end;
                pseudo.push(item);
            } else {
                break;
            }
        }

        Ok(PageSelector {
            name,
            pseudo,
            span: Span { start, end },
        })
    }
}

impl<'s, A> Parse<'s, A> for PageSelectorList<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let first = input.parse::<PageSelector<A>>()?;
        let mut span = first.span.clone();

        let mut selectors = Vec::with_capacity_in(1, input.allocator.clone());
        selectors.push(first);
        let mut comma_spans = Vec::new_in(input.allocator.clone());
        while let Some((_, comma_span)) = eat!(input, Comma) {
            comma_spans.push(comma_span);
            selectors.push(input.parse()?);
        }

        if let Some(last) = selectors.last() {
            span.end = last.span.end;
        }
        Ok(PageSelectorList {
            selectors,
            comma_spans,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for PseudoPage<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, colon_span) = expect!(input, Colon);
        let name = input.parse::<InterpolableIdent<A>>()?;

        let name_span = name.span();
        util::assert_no_trivias(&colon_span, name_span)?;

        let span = Span {
            start: colon_span.start,
            end: name_span.end,
        };
        Ok(PseudoPage { name, span })
    }
}
