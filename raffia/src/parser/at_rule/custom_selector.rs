use super::Parser;
use crate::{Parse, ast::*, error::PResult, expect, peek, pos::Span, tokenizer::Token, util};
use std::alloc::Allocator;

impl<'s, A> Parse<'s, A> for CustomSelector<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let prefix_arg = if matches!(peek!(input).token, Token::DollarVar(..)) {
            Some(input.parse::<CustomSelectorArg>()?)
        } else {
            None
        };

        let (_, colon_span) = expect!(input, Colon);
        if let Some(prefix_arg) = &prefix_arg {
            util::assert_no_trivias(&prefix_arg.span, &colon_span)?;
        }
        let name = input.parse::<Ident>()?;
        util::assert_no_trivias(&colon_span, &name.span)?;

        let args = if matches!(peek!(input).token, Token::LParen(..)) {
            Some(input.parse::<CustomSelectorArgs<A>>()?)
        } else {
            None
        };

        let span = Span {
            start: prefix_arg
                .as_ref()
                .map(|prefix_arg| prefix_arg.span.start)
                .unwrap_or(name.span.start),
            end: args
                .as_ref()
                .map(|args| args.span.end)
                .unwrap_or(name.span.end),
        };
        Ok(CustomSelector {
            prefix_arg,
            name,
            args,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for CustomSelectorArg<'s>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (dollar_var, dollar_var_span) = expect!(input, DollarVar);
        Ok(CustomSelectorArg {
            name: (
                dollar_var.ident,
                Span {
                    start: dollar_var_span.start + 1,
                    end: dollar_var_span.end,
                },
            )
                .into(),
            span: dollar_var_span,
        })
    }
}

impl<'s, A> Parse<'s, A> for CustomSelectorArgs<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, Span { start, .. }) = expect!(input, LParen);

        let mut args = Vec::new_in(input.allocator.clone());
        let mut comma_spans = Vec::new_in(input.allocator.clone());
        while !matches!(peek!(input).token, Token::RParen(..)) {
            args.push(input.parse()?);
            if !matches!(peek!(input).token, Token::RParen(..)) {
                comma_spans.push(expect!(input, Comma).1);
            }
        }

        let (_, Span { end, .. }) = expect!(input, RParen);
        Ok(CustomSelectorArgs {
            args,
            comma_spans,
            span: Span { start, end },
        })
    }
}

// https://drafts.csswg.org/css-extensions/#custom-selectors
impl<'s, A> Parse<'s, A> for CustomSelectorPrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let custom_selector = input.parse::<CustomSelector<A>>()?;
        let selector = input.parse::<SelectorList<A>>()?;
        let span = Span {
            start: custom_selector.span.start,
            end: selector.span.end,
        };
        Ok(CustomSelectorPrelude {
            custom_selector,
            selector,
            span,
        })
    }
}
