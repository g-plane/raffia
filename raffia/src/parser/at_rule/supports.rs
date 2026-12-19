use super::Parser;
use crate::{
    Parse,
    ast::*,
    error::{Error, ErrorKind, PResult},
    expect, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
};
use std::alloc::Allocator;

// https://drafts.csswg.org/css-conditional-3/#at-supports
impl<'s, A> Parse<'s, A> for SupportsCondition<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Token::Ident(token) = &peek!(input).token
            && token.name().eq_ignore_ascii_case("not")
        {
            let keyword = input.parse::<Ident>()?;
            let condition = input.parse::<SupportsInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: condition.span().end,
            };
            let mut conditions = Vec::with_capacity_in(1, input.allocator.clone());
            conditions.push(SupportsConditionKind::Not(SupportsNot {
                keyword,
                condition,
                span: span.clone(),
            }));
            Ok(SupportsCondition { conditions, span })
        } else {
            let first = input.parse::<SupportsInParens<A>>()?;
            let mut span = first.span().clone();
            let mut conditions = Vec::with_capacity_in(1, input.allocator.clone());
            conditions.push(SupportsConditionKind::SupportsInParens(first));
            while let Token::Ident(ident) = &peek!(input).token {
                let name = ident.name();
                if name.eq_ignore_ascii_case("and") {
                    let ident = input.parse::<Ident>()?;
                    let condition = input.parse::<SupportsInParens<A>>()?;
                    let span = Span {
                        start: ident.span.start,
                        end: condition.span().end,
                    };
                    conditions.push(SupportsConditionKind::And(SupportsAnd {
                        keyword: ident,
                        condition,
                        span,
                    }));
                } else if name.eq_ignore_ascii_case("or") {
                    let ident = input.parse::<Ident>()?;
                    let condition = input.parse::<SupportsInParens<A>>()?;
                    let span = Span {
                        start: ident.span.start,
                        end: condition.span().end,
                    };
                    conditions.push(SupportsConditionKind::Or(SupportsOr {
                        keyword: ident,
                        condition,
                        span,
                    }));
                } else {
                    break;
                }
            }
            if let Some(last) = conditions.last() {
                span.end = last.span().end;
            }
            Ok(SupportsCondition { conditions, span })
        }
    }
}

impl<'s, A> Parse<'s, A> for SupportsInParens<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        match peek!(input) {
            TokenWithSpan {
                token: Token::LParen(..),
                ..
            } => input
                .try_parse(|parser| {
                    parser.parse::<SupportsDecl<A>>().map(|supports_decl| {
                        let span = supports_decl.span.clone();
                        SupportsInParens {
                            kind: SupportsInParensKind::Feature(Box::new_in(
                                supports_decl,
                                parser.allocator.clone(),
                            )),
                            span,
                        }
                    })
                })
                .or_else(|_| {
                    let (_, Span { start, .. }) = expect!(input, LParen);
                    let condition = input.parse()?;
                    let (_, Span { end, .. }) = expect!(input, RParen);
                    Ok(SupportsInParens {
                        kind: SupportsInParensKind::SupportsCondition(condition),
                        span: Span { start, end },
                    })
                }),
            TokenWithSpan {
                token: Token::Ident(..),
                ..
            } => {
                let function_ident = input.parse::<Ident>()?;
                if function_ident.name.eq_ignore_ascii_case("selector") {
                    expect!(input, LParen);
                    let selector_list = input.parse::<SelectorList<A>>()?;
                    expect!(input, RParen);
                    let span = selector_list.span.clone();
                    Ok(SupportsInParens {
                        kind: SupportsInParensKind::Selector(selector_list),
                        span,
                    })
                } else {
                    let function =
                        input.parse_function(InterpolableIdent::Literal(function_ident))?;
                    let span = function.span.clone();
                    Ok(SupportsInParens {
                        kind: SupportsInParensKind::Function(function),
                        span,
                    })
                }
            }
            TokenWithSpan { token, span } => Err(Error {
                kind: ErrorKind::Unexpected("'('", token.symbol()),
                span: span.clone(),
            }),
        }
    }
}

impl<'s, A> Parse<'s, A> for SupportsDecl<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let start = expect!(input, LParen).1.start;
        let decl = input.parse()?;
        let end = expect!(input, RParen).1.end;
        Ok(SupportsDecl {
            decl,
            span: Span { start, end },
        })
    }
}
