use super::Parser;
use crate::{
    Parse,
    ast::*,
    eat,
    error::{Error, ErrorKind, PResult},
    expect, expect_without_trivias, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
};
use std::alloc::Allocator;

impl<'s, A> Parse<'s, A> for ContainerCondition<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Token::Ident(ident) = &peek!(input).token
            && ident.name().eq_ignore_ascii_case("not")
        {
            let container_condition_not = input.parse::<ContainerConditionNot<A>>()?;
            let span = container_condition_not.span.clone();
            let mut conditions = Vec::with_capacity_in(1, input.allocator.clone());
            conditions.push(ContainerConditionKind::Not(container_condition_not));
            Ok(ContainerCondition { conditions, span })
        } else {
            let first = input.parse::<QueryInParens<A>>()?;
            let mut span = first.span.clone();
            let mut conditions = Vec::with_capacity_in(1, input.allocator.clone());
            conditions.push(ContainerConditionKind::QueryInParens(first));
            if let Token::Ident(ident) = &peek!(input).token {
                let name = ident.name();
                if name.eq_ignore_ascii_case("and") {
                    loop {
                        conditions.push(ContainerConditionKind::And(input.parse()?));
                        if let Token::Ident(ident) = &peek!(input).token
                            && ident.name().eq_ignore_ascii_case("and")
                        {
                        } else {
                            break;
                        }
                    }
                } else if name.eq_ignore_ascii_case("or") {
                    loop {
                        conditions.push(ContainerConditionKind::Or(input.parse()?));
                        if let Token::Ident(ident) = &peek!(input).token
                            && ident.name().eq_ignore_ascii_case("or")
                        {
                        } else {
                            break;
                        }
                    }
                }
            }

            if let Some(last) = conditions.last() {
                span.end = last.span().end;
            }
            Ok(ContainerCondition { conditions, span })
        }
    }
}

impl<'s, A> Parse<'s, A> for ContainerConditionAnd<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("and") {
            let query_in_parens = input.parse::<QueryInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: query_in_parens.span.end,
            };
            Ok(ContainerConditionAnd {
                keyword,
                query_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectContainerConditionAnd,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for ContainerConditionNot<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("not") {
            let query_in_parens = input.parse::<QueryInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: query_in_parens.span.end,
            };
            Ok(ContainerConditionNot {
                keyword,
                query_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectContainerConditionNot,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for ContainerConditionOr<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("or") {
            let query_in_parens = input.parse::<QueryInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: query_in_parens.span.end,
            };
            Ok(ContainerConditionOr {
                keyword,
                query_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectContainerConditionOr,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for QueryInParens<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Some((_, Span { start, .. })) = eat!(input, LParen) {
            let kind = if let Ok(container_condition) = input.try_parse(ContainerCondition::parse) {
                QueryInParensKind::ContainerCondition(container_condition)
            } else {
                QueryInParensKind::SizeFeature(Box::new_in(input.parse()?, input.allocator.clone()))
            };
            let (_, Span { end, .. }) = expect!(input, RParen);
            Ok(QueryInParens {
                kind,
                span: Span { start, end },
            })
        } else {
            let (style_keyword, ident_span) = expect!(input, Ident);
            let keyword = style_keyword.name();
            if keyword.eq_ignore_ascii_case("style") {
                expect_without_trivias!(input, LParen);
                let kind = input.parse().map(QueryInParensKind::StyleQuery)?;
                let (_, Span { end, .. }) = expect!(input, RParen);
                Ok(QueryInParens {
                    kind,
                    span: Span {
                        start: ident_span.start,
                        end,
                    },
                })
            } else if keyword.eq_ignore_ascii_case("scroll-state") {
                // https://drafts.csswg.org/css-conditional-5/#scroll-state-container
                expect_without_trivias!(input, LParen);
                let kind = input.parse().map(|media| {
                    QueryInParensKind::ScrollState(Box::new_in(media, input.allocator.clone()))
                })?;
                let (_, Span { end, .. }) = expect!(input, RParen);
                Ok(QueryInParens {
                    kind,
                    span: Span {
                        start: ident_span.start,
                        end,
                    },
                })
            } else if keyword.eq_ignore_ascii_case("anchored") {
                // https://drafts.csswg.org/css-anchor-position-2/#container-rule-anchored
                // https://github.com/web-platform-tests/wpt/blob/master/css/css-anchor-position/container-queries/at-container-anchored-parsing.html
                expect_without_trivias!(input, LParen);
                let kind = input.parse().map(QueryInParensKind::Anchored)?;
                let (_, Span { end, .. }) = expect!(input, RParen);
                Ok(QueryInParens {
                    kind,
                    span: Span {
                        start: ident_span.start,
                        end,
                    },
                })
            } else {
                Err(Error {
                    kind: ErrorKind::ExpectStyleQuery,
                    span: ident_span,
                })
            }
        }
    }
}

impl<'s, A> Parse<'s, A> for StyleCondition<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Token::Ident(ident) = &peek!(input).token
            && ident.name().eq_ignore_ascii_case("not")
        {
            let style_condition_not = input.parse::<StyleConditionNot<A>>()?;
            let span = style_condition_not.span.clone();
            let mut conditions = Vec::with_capacity_in(1, input.allocator.clone());
            conditions.push(StyleConditionKind::Not(style_condition_not));
            Ok(StyleCondition { conditions, span })
        } else {
            let first = input.parse::<StyleInParens<A>>()?;
            let mut span = first.span.clone();
            let mut conditions = Vec::with_capacity_in(1, input.allocator.clone());
            conditions.push(StyleConditionKind::StyleInParens(first));
            if let Token::Ident(ident) = &peek!(input).token {
                let name = ident.name();
                if name.eq_ignore_ascii_case("and") {
                    loop {
                        conditions.push(StyleConditionKind::And(input.parse()?));
                        if let Token::Ident(ident) = &peek!(input).token
                            && ident.name().eq_ignore_ascii_case("and")
                        {
                        } else {
                            break;
                        }
                    }
                } else if name.eq_ignore_ascii_case("or") {
                    loop {
                        conditions.push(StyleConditionKind::Or(input.parse()?));
                        if let Token::Ident(ident) = &peek!(input).token
                            && ident.name().eq_ignore_ascii_case("or")
                        {
                        } else {
                            break;
                        }
                    }
                }
            }

            if let Some(last) = conditions.last() {
                span.end = last.span().end;
            }
            Ok(StyleCondition { conditions, span })
        }
    }
}

impl<'s, A> Parse<'s, A> for StyleConditionAnd<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let ident = input.parse::<Ident>()?;
        if ident.name.eq_ignore_ascii_case("and") {
            let style_in_parens = input.parse::<StyleInParens<A>>()?;
            let span = Span {
                start: ident.span.start,
                end: style_in_parens.span.end,
            };
            Ok(StyleConditionAnd {
                keyword: ident,
                style_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectStyleConditionAnd,
                span: ident.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for StyleConditionNot<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("not") {
            let style_in_parens = input.parse::<StyleInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: style_in_parens.span.end,
            };
            Ok(StyleConditionNot {
                keyword,
                style_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectStyleConditionNot,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for StyleConditionOr<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("or") {
            let style_in_parens = input.parse::<StyleInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: style_in_parens.span.end,
            };
            Ok(StyleConditionOr {
                keyword,
                style_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectStyleConditionOr,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for StyleInParens<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, Span { start, .. }) = expect!(input, LParen);
        let kind = input.parse()?;
        let (_, Span { end, .. }) = expect!(input, RParen);
        Ok(StyleInParens {
            kind,
            span: Span { start, end },
        })
    }
}

impl<'s, A> Parse<'s, A> for StyleInParensKind<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Ok(style_condition) = input.try_parse(StyleCondition::parse) {
            Ok(StyleInParensKind::Condition(style_condition))
        } else {
            input.parse().map(StyleInParensKind::Feature)
        }
    }
}

impl<'s, A> Parse<'s, A> for StyleQuery<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Ok(condition) = input.try_parse(StyleCondition::parse) {
            Ok(StyleQuery::Condition(condition))
        } else {
            let feature = input.parse().map(StyleQuery::Feature);
            eat!(input, Semicolon);
            feature
        }
    }
}

// https://drafts.csswg.org/css-contain-3/#container-rule
impl<'s, A> Parse<'s, A> for ContainerPrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let name = input.try_parse(|parser| match parser.parse()? {
            InterpolableIdent::Literal(ident)
                if ident.name.eq_ignore_ascii_case("not")
                    || ident.name.eq_ignore_ascii_case("scroll-state")
                    || ident.name.eq_ignore_ascii_case("anchored") =>
            {
                Err(Error {
                    kind: ErrorKind::TryParseError,
                    span: ident.span,
                })
            }
            InterpolableIdent::Literal(ident) if ident.name.eq_ignore_ascii_case("style") => {
                if let TokenWithSpan {
                    token: Token::LParen(..),
                    span,
                } = peek!(parser)
                    && span.start == ident.span.end
                {
                    Err(Error {
                        kind: ErrorKind::TryParseError,
                        span: ident.span,
                    })
                } else {
                    Ok(InterpolableIdent::Literal(ident))
                }
            }
            ident => Ok(ident),
        });
        let condition = input.parse::<ContainerCondition<A>>()?;
        let mut span = condition.span().clone();
        if let Ok(name) = &name {
            span.start = name.span().start;
        }
        Ok(ContainerPrelude {
            name: name.ok(),
            condition,
            span,
        })
    }
}
