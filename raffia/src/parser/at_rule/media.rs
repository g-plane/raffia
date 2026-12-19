use super::Parser;
use crate::{
    Parse, Syntax,
    ast::*,
    bump, eat,
    error::{Error, ErrorKind, PResult},
    expect, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
};
use std::alloc::Allocator;

impl<'s, A> Parse<'s, A> for MediaAnd<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("and") {
            let media_in_parens = input.parse::<MediaInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: media_in_parens.span.end,
            };
            Ok(MediaAnd {
                keyword,
                media_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectMediaAnd,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for MediaConditionAfterMediaType<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let and: Ident = match bump!(input) {
            TokenWithSpan {
                token: Token::Ident(ident),
                span,
            } if ident.name().eq_ignore_ascii_case("and") => (ident, span).into(),
            TokenWithSpan { span, .. } => {
                return Err(Error {
                    kind: ErrorKind::ExpectMediaAnd,
                    span,
                });
            }
        };

        let condition = input.parse_media_condition(/* allow_or */ false)?;

        let span = Span {
            start: and.span.start,
            end: condition.span.end,
        };
        Ok(MediaConditionAfterMediaType {
            and,
            condition,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for MediaFeature<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        match input.parse_media_feature_value()? {
            ComponentValue::InterpolableIdent(ident) => match &peek!(input).token {
                Token::Colon(..) => input
                    .parse_media_feature_plain(ident)
                    .map(MediaFeature::Plain),
                Token::LessThan(..)
                | Token::LessThanEqual(..)
                | Token::GreaterThan(..)
                | Token::GreaterThanEqual(..)
                | Token::Equal(..) => input.parse_media_feature_range_or_range_interval(
                    ComponentValue::InterpolableIdent(ident),
                ),
                _ => {
                    let span = ident.span().clone();
                    Ok(MediaFeature::Boolean(MediaFeatureBoolean {
                        name: MediaFeatureName::Ident(ident),
                        span,
                    }))
                }
            },
            ComponentValue::SassVariable(variable) => {
                let span = variable.span.clone();
                Ok(MediaFeature::Boolean(MediaFeatureBoolean {
                    name: MediaFeatureName::SassVariable(variable),
                    span,
                }))
            }
            value => input.parse_media_feature_range_or_range_interval(value),
        }
    }
}

impl<'s, A> Parse<'s, A> for MediaFeatureComparison
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        match bump!(input) {
            TokenWithSpan {
                token: Token::LessThan(..),
                span,
            } => Ok(MediaFeatureComparison {
                kind: MediaFeatureComparisonKind::LessThan,
                span,
            }),
            TokenWithSpan {
                token: Token::LessThanEqual(..),
                span,
            } => Ok(MediaFeatureComparison {
                kind: MediaFeatureComparisonKind::LessThanOrEqual,
                span,
            }),
            TokenWithSpan {
                token: Token::GreaterThan(..),
                span,
            } => Ok(MediaFeatureComparison {
                kind: MediaFeatureComparisonKind::GreaterThan,
                span,
            }),
            TokenWithSpan {
                token: Token::GreaterThanEqual(..),
                span,
            } => Ok(MediaFeatureComparison {
                kind: MediaFeatureComparisonKind::GreaterThanOrEqual,
                span,
            }),
            TokenWithSpan {
                token: Token::Equal(..),
                span,
            } => Ok(MediaFeatureComparison {
                kind: MediaFeatureComparisonKind::Equal,
                span,
            }),
            TokenWithSpan { span, .. } => Err(Error {
                kind: ErrorKind::ExpectMediaFeatureComparison,
                span,
            }),
        }
    }
}

impl<'s, A> Parse<'s, A> for MediaInParens<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, Span { start, .. }) = expect!(input, LParen);
        let kind = input.parse()?;
        let (_, Span { end, .. }) = expect!(input, RParen);
        Ok(MediaInParens {
            kind,
            span: Span { start, end },
        })
    }
}

impl<'s, A> Parse<'s, A> for MediaInParensKind<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Ok(media_condition) =
            input.try_parse(|parser| parser.parse_media_condition(/* allow_or */ true))
        {
            Ok(MediaInParensKind::MediaCondition(media_condition))
        } else {
            input.parse().map(|feature| {
                MediaInParensKind::MediaFeature(Box::new_in(feature, input.allocator.clone()))
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for MediaNot<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("not") {
            let media_in_parens = input.parse::<MediaInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: media_in_parens.span.end,
            };
            Ok(MediaNot {
                keyword,
                media_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectMediaNot,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for MediaOr<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let keyword = input.parse::<Ident>()?;
        if keyword.name.eq_ignore_ascii_case("or") {
            let media_in_parens = input.parse::<MediaInParens<A>>()?;
            let span = Span {
                start: keyword.span.start,
                end: media_in_parens.span.end,
            };
            Ok(MediaOr {
                keyword,
                media_in_parens,
                span,
            })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectMediaOr,
                span: keyword.span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for MediaQuery<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        if let Ok(condition_only) =
            input.try_parse(|parser| parser.parse_media_condition(/* allow_or */ true))
        {
            Ok(MediaQuery::ConditionOnly(condition_only))
        } else if input.syntax == Syntax::Less {
            match peek!(input).token {
                Token::AtKeyword(..) => {
                    input
                        .parse_less_maybe_variable_or_with_lookups()
                        .map(|value| match value {
                            ComponentValue::LessVariable(variable) => {
                                MediaQuery::LessVariable(variable)
                            }
                            ComponentValue::LessNamespaceValue(namespace_value) => {
                                MediaQuery::LessNamespaceValue(namespace_value)
                            }
                            _ => unreachable!(),
                        })
                }
                Token::Dot(..) | Token::Hash(..) => input.parse().map(|less_namespace_value| {
                    MediaQuery::LessNamespaceValue(Box::new_in(
                        less_namespace_value,
                        input.allocator.clone(),
                    ))
                }),
                _ => input.parse_media_query_with_type_or_function(),
            }
        } else {
            input.parse_media_query_with_type_or_function()
        }
    }
}

// https://www.w3.org/TR/mediaqueries-4/#mq-syntax
impl<'s, A> Parse<'s, A> for MediaQueryList<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let first = input.parse::<MediaQuery<A>>()?;
        let mut span = first.span().clone();

        let mut queries = Vec::with_capacity_in(1, input.allocator.clone());
        queries.push(first);
        let mut comma_spans = Vec::new_in(input.allocator.clone());
        while let Some((_, comma_span)) = eat!(input, Comma) {
            comma_spans.push(comma_span);
            queries.push(input.parse()?);
        }
        debug_assert_eq!(comma_spans.len() + 1, queries.len());

        // SAFETY: it has at least one element.
        span.end = unsafe {
            let index = queries.len() - 1;
            queries.get_unchecked(index).span().end
        };
        Ok(MediaQueryList {
            queries,
            comma_spans,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for MediaQueryWithType<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let modifier = if let Token::Ident(ident) = &peek!(input).token {
            let name = ident.name();
            if name.eq_ignore_ascii_case("not") || name.eq_ignore_ascii_case("only") {
                Some(input.parse::<Ident>()?)
            } else {
                None
            }
        } else {
            None
        };
        let media_type = input.parse::<InterpolableIdent<A>>()?;
        if let InterpolableIdent::Literal(Ident { name, span, .. }) = &media_type
            && (name.eq_ignore_ascii_case("only")
                || name.eq_ignore_ascii_case("not")
                || name.eq_ignore_ascii_case("and")
                || name.eq_ignore_ascii_case("or")
                || name.eq_ignore_ascii_case("layer"))
        {
            input.recoverable_errors.push(Error {
                kind: ErrorKind::MediaTypeKeywordDisallowed(name.to_string()),
                span: span.clone(),
            });
        }
        let condition = if let Token::Ident(ident) = &peek!(input).token
            && ident.name().eq_ignore_ascii_case("and")
        {
            input.parse::<MediaConditionAfterMediaType<A>>().map(Some)?
        } else {
            None
        };

        let mut span = media_type.span().clone();
        if let Some(modifier) = &modifier {
            span.start = modifier.span.start;
        }
        if let Some(condition) = &condition {
            span.end = condition.span.end;
        }
        Ok(MediaQueryWithType {
            modifier,
            media_type,
            condition,
            span,
        })
    }
}

impl<'s, A> Parser<'s, A>
where
    A: Allocator + Clone,
{
    fn parse_media_condition(&mut self, allow_or: bool) -> PResult<MediaCondition<'s, A>> {
        if let Token::Ident(ident) = &peek!(self).token
            && ident.name().eq_ignore_ascii_case("not")
        {
            let media_not = self.parse::<MediaNot<A>>()?;
            let span = media_not.span.clone();
            let mut conditions = Vec::with_capacity_in(1, self.allocator.clone());
            conditions.push(MediaConditionKind::Not(media_not));
            Ok(MediaCondition { conditions, span })
        } else {
            let first = self.parse::<MediaInParens<A>>()?;
            let mut span = first.span.clone();
            let mut conditions = Vec::with_capacity_in(1, self.allocator.clone());
            conditions.push(MediaConditionKind::MediaInParens(first));
            if let Token::Ident(ident) = &peek!(self).token {
                let name = ident.name();
                if name.eq_ignore_ascii_case("and") {
                    loop {
                        conditions.push(MediaConditionKind::And(self.parse()?));
                        if let Token::Ident(ident) = &peek!(self).token
                            && ident.name().eq_ignore_ascii_case("and")
                        {
                        } else {
                            break;
                        }
                    }
                } else if allow_or && name.eq_ignore_ascii_case("or") {
                    loop {
                        conditions.push(MediaConditionKind::Or(self.parse()?));
                        if let Token::Ident(ident) = &peek!(self).token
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
            Ok(MediaCondition { conditions, span })
        }
    }

    fn parse_media_feature_plain(
        &mut self,
        ident: InterpolableIdent<'s, A>,
    ) -> PResult<MediaFeaturePlain<'s, A>> {
        let (_, colon_span) = expect!(self, Colon);
        let value = self.parse_media_feature_value()?;
        let span = Span {
            start: ident.span().start,
            end: value.span().end,
        };
        Ok(MediaFeaturePlain {
            name: MediaFeatureName::Ident(ident),
            colon_span,
            value,
            span,
        })
    }

    fn parse_media_feature_range_or_range_interval(
        &mut self,
        left: ComponentValue<'s, A>,
    ) -> PResult<MediaFeature<'s, A>> {
        let comparison = self.parse()?;
        let name_or_right = self.parse_media_feature_value()?;
        if let ComponentValue::InterpolableIdent(ident) = name_or_right {
            if matches!(
                peek!(self).token,
                Token::LessThan(..)
                    | Token::LessThanEqual(..)
                    | Token::GreaterThan(..)
                    | Token::GreaterThanEqual(..)
                    | Token::Equal(..)
            ) {
                let right_comparison = self.parse()?;
                let right = self.parse_media_feature_value()?;
                let span = Span {
                    start: left.span().start,
                    end: right.span().end,
                };
                Ok(MediaFeature::RangeInterval(MediaFeatureRangeInterval {
                    left,
                    left_comparison: comparison,
                    name: MediaFeatureName::Ident(ident),
                    right_comparison,
                    right,
                    span,
                }))
            } else {
                let span = Span {
                    start: left.span().start,
                    end: ident.span().end,
                };
                Ok(MediaFeature::Range(MediaFeatureRange {
                    left,
                    comparison,
                    right: ComponentValue::InterpolableIdent(ident),
                    span,
                }))
            }
        } else {
            if !matches!(left, ComponentValue::InterpolableIdent(..))
                && !matches!(name_or_right, ComponentValue::InterpolableIdent(..))
            {
                self.recoverable_errors.push(Error {
                    kind: ErrorKind::ExpectMediaFeatureName,
                    span: name_or_right.span().clone(),
                });
            }
            let span = Span {
                start: left.span().start,
                end: name_or_right.span().end,
            };
            Ok(MediaFeature::Range(MediaFeatureRange {
                left,
                comparison,
                right: name_or_right,
                span,
            }))
        }
    }

    fn parse_media_feature_value(&mut self) -> PResult<ComponentValue<'s, A>> {
        let value = match self.syntax {
            Syntax::Css => self.parse_component_value_atom()?,
            Syntax::Scss | Syntax::Sass => {
                self.parse_sass_bin_expr(/* allow_comparison */ false)?
            }
            Syntax::Less => self.parse_less_operation(/* allow_mixin_call */ true)?,
        };
        match value {
            ComponentValue::Number(number)
                if number.value >= 0.0 && matches!(peek!(self).token, Token::Solidus(..)) =>
            {
                self.parse_ratio(number).map(ComponentValue::Ratio)
            }
            value => Ok(value),
        }
    }

    fn parse_media_query_with_type_or_function(&mut self) -> PResult<MediaQuery<'s, A>> {
        let media_query_with_type = self.parse::<MediaQueryWithType<A>>()?;
        match (media_query_with_type, peek!(self)) {
            (
                MediaQueryWithType {
                    modifier: None,
                    media_type: name,
                    condition: None,
                    span: mq_span,
                },
                TokenWithSpan {
                    token: crate::token::Token::LParen(..),
                    span: lparen_span,
                },
            ) if mq_span.end == lparen_span.start => {
                bump!(self);
                let args = self.parse_function_args()?;
                let (_, Span { end, .. }) = expect!(self, RParen);
                Ok(MediaQuery::Function(Function {
                    name: FunctionName::Ident(name),
                    args,
                    span: Span {
                        start: mq_span.start,
                        end,
                    },
                }))
            }
            (media_query_with_type, _) => Ok(MediaQuery::WithType(media_query_with_type)),
        }
    }
}
