use super::Parser;
use crate::{
    Parse,
    ast::*,
    bump, eat,
    error::{Error, ErrorKind, PResult},
    expect, expect_without_trivias, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
    util,
};
use std::alloc::Allocator;

struct Params<'s, A>
where
    A: Allocator,
{
    params: Vec<FunctionParam<'s, A>, A>,
    comma_spans: Vec<Span, A>,
    close_paren_span: Span,
}

// https://drafts.csswg.org/css-mixins-1/#apply-rule
impl<'s, A> Parse<'s, A> for Apply<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let ident = input.parse::<Ident>()?;
        if !ident.name.starts_with("--") {
            input.recoverable_errors.push(Error {
                kind: ErrorKind::ExpectDashedIdent,
                span: ident.span.clone(),
            });
        }

        if let TokenWithSpan {
            token: Token::LParen(..),
            span,
        } = peek!(input)
        {
            util::assert_no_trivias(&ident.span, span)?;
            input
                .parse_function(InterpolableIdent::Literal(ident))
                .map(Apply::Function)
        } else {
            Ok(Apply::Ident(ident))
        }
    }
}

impl<'s, A> Parse<'s, A> for CssType<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Token::Ident(ident) = &peek!(input).token
            && ident.name().eq_ignore_ascii_case("type")
        {
            input
                .try_parse(Function::parse)
                .map(CssType::Type)
                .or_else(|_| input.parse().map(CssType::SyntaxComponent))
        } else {
            input.parse().map(CssType::SyntaxComponent)
        }
    }
}

impl<'s, A> Parse<'s, A> for FunctionParam<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let name = input.parse::<Ident>()?;
        if !name.name.starts_with("--") {
            input.recoverable_errors.push(Error {
                kind: ErrorKind::ExpectDashedIdent,
                span: name.span.clone(),
            });
        }

        let ty = if matches!(&peek!(input).token, Token::LessThan(..) | Token::Ident(..)) {
            Some(input.parse::<CssType<A>>()?)
        } else {
            None
        };

        let default_value = if let Some((_, colon_span)) = eat!(input, Colon) {
            let mut span = colon_span.clone();
            let value = if matches!(&peek!(input).token, Token::RParen(..) | Token::Comma(..)) {
                None
            } else {
                let value = input.parse::<ComponentValue<A>>()?;
                span.end = value.span().end;
                Some(value)
            };
            Some(FunctionParamDefaultValue {
                colon_span,
                value,
                span,
            })
        } else {
            None
        };

        let span = Span {
            start: name.span.start,
            end: default_value
                .as_ref()
                .map(|default_value| default_value.span.end)
                .or_else(|| ty.as_ref().map(|ty| ty.span().end))
                .unwrap_or(name.span.end),
        };
        Ok(FunctionParam {
            name,
            ty,
            default_value,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for FunctionReturnType<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let token_with_span = peek!(input);
        if let Token::Ident(ident) = &token_with_span.token
            && ident.raw.eq_ignore_ascii_case("returns")
        {
            let TokenWithSpan {
                span: Span { start, .. },
                ..
            } = bump!(input);
            let ty = input.parse::<CssType<A>>()?;
            let span = Span {
                start,
                end: ty.span().end,
            };
            Ok(FunctionReturnType { ty, span })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectReturns,
                span: token_with_span.span.clone(),
            })
        }
    }
}

// https://drafts.csswg.org/css-mixins-1/#function-rule
impl<'s, A> Parse<'s, A> for FunctionSignature<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let name = input.parse::<Ident>()?;
        if !name.name.starts_with("--") {
            input.recoverable_errors.push(Error {
                kind: ErrorKind::ExpectDashedIdent,
                span: name.span.clone(),
            });
        }
        let mut span = name.span.clone();
        let (_, open_paren_span) = expect_without_trivias!(input, LParen);

        let Params {
            params,
            comma_spans: param_comma_spans,
            close_paren_span,
        } = input.parse_params(&mut span)?;

        let returns = if let Token::Ident(ident) = &peek!(input).token
            && ident.raw.eq_ignore_ascii_case("returns")
        {
            let returns = input.parse::<FunctionReturnType<A>>()?;
            span.end = returns.span.end;
            Some(returns)
        } else {
            None
        };

        Ok(FunctionSignature {
            name,
            open_paren_span,
            params,
            param_comma_spans,
            close_paren_span,
            returns,
            span,
        })
    }
}

// https://drafts.csswg.org/css-mixins-1/#mixin-rule
impl<'s, A> Parse<'s, A> for Mixin<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let name = input.parse::<Ident>()?;
        if !name.name.starts_with("--") {
            input.recoverable_errors.push(Error {
                kind: ErrorKind::ExpectDashedIdent,
                span: name.span.clone(),
            });
        }
        let open_paren_span = if let Some((_, span)) = eat!(input, LParen) {
            util::assert_no_trivias(&name.span, &span)?;
            span
        } else {
            return Ok(Mixin::Ident(name));
        };
        let mut span = name.span.clone();

        let Params {
            params,
            comma_spans: param_comma_spans,
            close_paren_span,
        } = input.parse_params(&mut span)?;

        Ok(Mixin::FunctionSignature(Box::new_in(
            FunctionSignature {
                name,
                open_paren_span,
                params,
                param_comma_spans,
                close_paren_span,
                returns: None,
                span,
            },
            input.allocator.clone(),
        )))
    }
}

// https://drafts.csswg.org/css-values-5/#typedef-syntax
impl<'s, A> Parse<'s, A> for Syntax<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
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
                let mut components = Vec::with_capacity_in(1, input.allocator.clone());
                let first = input.parse::<SyntaxComponent>()?;
                let mut span = first.span().clone();
                components.push(first);

                let mut combinator_spans = Vec::new_in(input.allocator.clone());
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

impl<'s, A> Parse<'s, A> for SyntaxComponent<'s>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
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
            util::assert_no_trivias(&component_span, &span)?;
            (Some(SyntaxMultiplierKind::CommaSeperated), Some(span.end))
        } else if let Some((_, span)) = eat!(input, Plus) {
            util::assert_no_trivias(&component_span, &span)?;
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

impl<'s, A> Parse<'s, A> for SyntaxType<'s>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, Span { start, .. }) = expect!(input, LessThan);
        let name = expect_without_trivias!(input, Ident).into();
        let (_, Span { end, .. }) = expect_without_trivias!(input, GreaterThan);
        Ok(SyntaxType {
            name,
            span: Span { start, end },
        })
    }
}

impl<'s, A> Parser<'s, A>
where
    A: Allocator + Clone,
{
    fn parse_params(&mut self, outer_span: &mut Span) -> PResult<Params<'s, A>> {
        let mut params = Vec::new_in(self.allocator.clone());
        let mut comma_spans = Vec::new_in(self.allocator.clone());
        let close_paren_span = loop {
            if let Some((_, paren_span)) = eat!(self, RParen) {
                outer_span.end = paren_span.end;
                break paren_span;
            }
            params.push(self.parse()?);
            if let Some((_, paren_span)) = eat!(self, RParen) {
                outer_span.end = paren_span.end;
                break paren_span;
            } else {
                comma_spans.push(expect!(self, Comma).1);
            }
        };
        Ok(Params {
            params,
            comma_spans,
            close_paren_span,
        })
    }
}
