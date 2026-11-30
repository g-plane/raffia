use super::Parser;
use crate::{
    Parse,
    ast::*,
    bump, eat,
    error::PResult,
    expect, expect_without_ws_or_comments, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
    util,
};

// https://drafts.csswg.org/css-values-5/#typedef-syntax
impl<'cmt, 's: 'cmt> Parse<'cmt, 's> for Syntax<'s> {
    fn parse(input: &mut Parser<'cmt, 's>) -> PResult<Self> {
        match peek!(input) {
            TokenWithSpan {
                token: Token::Asterisk(..),
                ..
            } => Ok(Syntax::Wildcard(bump!(input))),
            TokenWithSpan {
                token: Token::Str(..) | Token::StrTemplate(..),
                ..
            } => input.parse().map(Syntax::String),
            _ => {
                let mut components = Vec::with_capacity(1);
                let first = input.parse::<SyntaxComponent>()?;
                let mut span = first.span().clone();
                components.push(first);

                let mut combinator_spans = Vec::new();
                while let Some((_, combinator_span)) = eat!(input, Bar) {
                    combinator_spans.push(combinator_span);
                    let component = input.parse::<SyntaxComponent>()?;
                    span.end = component.span().end;
                    components.push(component);
                }

                Ok(Syntax::Components(SyntaxComponents {
                    components,
                    combinator_spans,
                    span,
                }))
            }
        }
    }
}

impl<'cmt, 's: 'cmt> Parse<'cmt, 's> for SyntaxComponent<'s> {
    fn parse(input: &mut Parser<'cmt, 's>) -> PResult<Self> {
        let component = if let Some(ident) = eat!(input, Ident) {
            SyntaxSingleComponent::Ident(ident.into())
        } else {
            let ty = input.parse::<SyntaxType>()?;
            if ty.name.name.eq_ignore_ascii_case("transform-list") {
                return Ok(SyntaxComponent::TransformList(ty));
            } else {
                SyntaxSingleComponent::Type(ty)
            }
        };
        let component_span = component.span().clone();

        let (multiplier, end) = if let Some((_, span)) = eat!(input, NumberSign) {
            util::assert_no_ws_or_comment(&component_span, &span)?;
            (Some(SyntaxMultiplierKind::CommaSeperated), Some(span.end))
        } else if let Some((_, span)) = eat!(input, Plus) {
            util::assert_no_ws_or_comment(&component_span, &span)?;
            (Some(SyntaxMultiplierKind::SpaceSeperated), Some(span.end))
        } else {
            (None, None)
        };

        Ok(SyntaxComponent::Single(SyntaxMultiComponent {
            component,
            multiplier,
            span: Span {
                start: component_span.start,
                end: end.unwrap_or(component_span.end),
            },
        }))
    }
}

impl<'cmt, 's: 'cmt> Parse<'cmt, 's> for SyntaxType<'s> {
    fn parse(input: &mut Parser<'cmt, 's>) -> PResult<Self> {
        let (_, Span { start, .. }) = expect!(input, LessThan);
        let name = expect_without_ws_or_comments!(input, Ident).into();
        let (_, Span { end, .. }) = expect_without_ws_or_comments!(input, GreaterThan);
        Ok(SyntaxType {
            name,
            span: Span { start, end },
        })
    }
}
