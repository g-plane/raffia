use super::Parser;
use crate::{
    Parse,
    ast::*,
    eat,
    error::{Error, ErrorKind, PResult},
    parser::state::ParserState,
    peek,
    pos::{Span, Spanned},
    tokenizer::Token,
    util,
};
use std::alloc::Allocator;

// https://drafts.csswg.org/css-animations/#keyframes
impl<'s, A> Parse<'s, A> for KeyframeBlock<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let first_selector = input.parse::<KeyframeSelector<A>>()?;
        let start = first_selector.span().start;

        let mut selectors = Vec::with_capacity_in(2, input.allocator.clone());
        selectors.push(first_selector);
        let mut comma_spans = Vec::new_in(input.allocator.clone());
        while let Some((_, comma_span)) = eat!(input, Comma) {
            comma_spans.push(comma_span);
            selectors.push(input.parse()?);
        }
        debug_assert_eq!(comma_spans.len() + 1, selectors.len());

        let block = input
            .with_state(ParserState {
                in_keyframes_at_rule: false,
                ..input.state.clone()
            })
            .parse::<SimpleBlock<A>>()?;

        let span = Span {
            start,
            end: block.span.end,
        };
        Ok(KeyframeBlock {
            selectors,
            comma_spans,
            block,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for KeyframeSelector<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if matches!(peek!(input).token, Token::Percentage(..)) {
            Ok(KeyframeSelector::Percentage(input.parse()?))
        } else {
            let ident = input.parse()?;
            if let InterpolableIdent::Literal(ident) = &ident
                && !ident.name.eq_ignore_ascii_case("from")
                && !ident.name.eq_ignore_ascii_case("to")
            {
                input.recoverable_errors.push(Error {
                    kind: ErrorKind::UnknownKeyframeSelectorIdent,
                    span: ident.span.clone(),
                });
            }
            Ok(KeyframeSelector::Ident(ident))
        }
    }
}

// https://drafts.csswg.org/css-animations/#keyframes
impl<'s, A> Parse<'s, A> for KeyframesName<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        match &peek!(input).token {
            Token::Ident(..) | Token::HashLBrace(..) | Token::AtLBraceVar(..) => {
                let ident = input.parse()?;
                if let InterpolableIdent::Literal(ident) = &ident
                    && (util::is_css_wide_keyword(&ident.name)
                        || ident.name.eq_ignore_ascii_case("default"))
                {
                    input.recoverable_errors.push(Error {
                        kind: ErrorKind::CSSWideKeywordDisallowed,
                        span: ident.span.clone(),
                    });
                }
                Ok(KeyframesName::Ident(ident))
            }
            Token::AtKeyword(..) => input.parse().map(KeyframesName::LessVariable),
            Token::Tilde(..) => input.parse().map(KeyframesName::LessEscapedStr),
            _ => input.parse().map(KeyframesName::Str),
        }
    }
}
