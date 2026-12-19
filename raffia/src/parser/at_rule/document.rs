use super::Parser;
use crate::{Parse, Spanned, ast::*, eat, error::PResult};
use std::alloc::Allocator;

// https://developer.mozilla.org/en-US/docs/Web/CSS/@document
impl<'s, A> Parse<'s, A> for DocumentPrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let first = input.parse::<DocumentPreludeMatcher<A>>()?;
        let mut span = first.span().clone();

        let mut matchers = Vec::with_capacity_in(1, input.allocator.clone());
        matchers.push(first);
        let mut comma_spans = Vec::new_in(input.allocator.clone());
        while let Some((_, comma_span)) = eat!(input, Comma) {
            comma_spans.push(comma_span);
            matchers.push(input.parse()?);
        }
        debug_assert_eq!(comma_spans.len() + 1, matchers.len());

        if let Some(last) = matchers.last() {
            span.end = last.span().end;
        }
        Ok(DocumentPrelude {
            matchers,
            comma_spans,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for DocumentPreludeMatcher<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Ok(url) = input.try_parse(Url::parse) {
            Ok(DocumentPreludeMatcher::Url(url))
        } else {
            input.parse().map(DocumentPreludeMatcher::Function)
        }
    }
}
