use super::{
    Parser,
    state::{ParserState, QualifiedRuleContext},
};
use crate::{
    Parse, Syntax,
    ast::*,
    bump, eat,
    error::{Error, ErrorKind, PResult},
    expect, peek,
    pos::{Span, Spanned},
    tokenizer::{Token, TokenWithSpan},
    util::{self, PairedToken},
};
use std::alloc::Allocator;

impl<'s, A> Parse<'s, A> for Declaration<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let prefix_token = eat!(input, Asterisk);

        let name = input
            .with_state(ParserState {
                qualified_rule_ctx: Some(QualifiedRuleContext::DeclarationName),
                ..input.state
            })
            .parse::<InterpolableIdent<A>>()?;

        let name_prefix = if let Some((_, span)) = prefix_token {
            util::assert_no_trivias(&span, name.span())?;
            Some('*')
        } else {
            None
        };

        // https://tailwindcss.com/docs/theme#overriding-the-default-theme
        let name_suffix = if let TokenWithSpan {
            token: Token::Asterisk(..),
            span,
        } = peek!(input)
            && name.span().end == span.start
        {
            bump!(input);
            Some('*')
        } else {
            None
        };

        let less_property_merge = if input.syntax == Syntax::Less {
            input.parse()?
        } else {
            None
        };

        let (_, colon_span) = expect!(input, Colon);
        let value = {
            let mut parser = input.with_state(ParserState {
                qualified_rule_ctx: Some(QualifiedRuleContext::DeclarationValue),
                ..input.state
            });
            if let InterpolableIdent::Literal(ident) = &name
                && (ident.name.starts_with("--")
                    || ident.name.eq_ignore_ascii_case("filter")
                        && if let Token::Ident(ident) = &peek!(parser).token {
                            // for IE-compatibility:
                            // filter: progid:DXImageTransform.Microsoft...
                            ident.name().eq_ignore_ascii_case("progid")
                        } else {
                            false
                        })
            {
                if parser.options.try_parsing_value_in_custom_property
                    && let Ok(values) = parser.try_parse(Parser::parse_declaration_value)
                {
                    values
                } else {
                    let mut values = Vec::with_capacity_in(3, parser.allocator.clone());
                    let mut pairs = Vec::with_capacity_in(1, parser.allocator.clone());
                    loop {
                        match &peek!(parser).token {
                            Token::Dedent(..) | Token::Linebreak(..) | Token::Eof(..) => break,
                            Token::Semicolon(..) if pairs.is_empty() => {
                                break;
                            }
                            Token::LParen(..) => {
                                pairs.push(PairedToken::Paren);
                            }
                            Token::RParen(..) => {
                                if let Some(PairedToken::Paren) = pairs.pop() {
                                } else {
                                    break;
                                }
                            }
                            Token::LBracket(..) => {
                                pairs.push(PairedToken::Bracket);
                            }
                            Token::RBracket(..) => {
                                if let Some(PairedToken::Bracket) = pairs.pop() {
                                } else {
                                    break;
                                }
                            }
                            Token::LBrace(..) | Token::HashLBrace(..) => {
                                pairs.push(PairedToken::Brace);
                            }
                            Token::RBrace(..) => {
                                if let Some(PairedToken::Brace) = pairs.pop() {
                                } else {
                                    break;
                                }
                            }
                            _ => {}
                        }
                        values.push(ComponentValue::TokenWithSpan(bump!(parser)));
                    }
                    values
                }
            } else {
                parser.parse_declaration_value()?
            }
        };

        let important = if let Token::Exclamation(..) = &peek!(input).token {
            input.parse::<ImportantAnnotation>().map(Some)?
        } else {
            None
        };

        let span = Span {
            start: name.span().start,
            end: if let Some(important) = &important {
                important.span.end
            } else if let Some(last) = value.last() {
                last.span().end
            } else {
                colon_span.end
            },
        };
        Ok(Declaration {
            name,
            name_prefix,
            name_suffix,
            colon_span,
            value,
            important,
            less_property_merge,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for ImportantAnnotation<'s>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let (_, span) = expect!(input, Exclamation);
        let ident: Ident = input.parse::<Ident>()?;
        let span = Span {
            start: span.start,
            end: ident.span.end,
        };
        if ident.name.eq_ignore_ascii_case("important") {
            Ok(ImportantAnnotation { ident, span })
        } else {
            Err(Error {
                kind: ErrorKind::ExpectImportantAnnotation,
                span,
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for QualifiedRule<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let selector_list = input
            .with_state(ParserState {
                qualified_rule_ctx: Some(QualifiedRuleContext::Selector),
                ..input.state
            })
            .parse::<SelectorList<A>>()?;
        let block = input.parse::<SimpleBlock<A>>()?;
        let span = Span {
            start: selector_list.span.start,
            end: block.span.end,
        };
        Ok(QualifiedRule {
            selector: selector_list,
            block,
            span,
        })
    }
}

impl<'s, A> Parse<'s, A> for SimpleBlock<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let is_sass = input.syntax == Syntax::Sass;
        let start = if is_sass {
            if let Some((_, span)) = eat!(input, Indent) {
                span.end
            } else {
                let offset = peek!(input).span.start;
                return Ok(SimpleBlock {
                    statements: Vec::new_in(input.allocator.clone()),
                    span: Span {
                        start: offset,
                        end: offset,
                    },
                });
            }
        } else {
            expect!(input, LBrace).1.start
        };

        let statements = input.parse_statements(/* is_top_level */ false)?;

        if is_sass {
            match bump!(input) {
                TokenWithSpan {
                    token: Token::Dedent(..) | Token::Eof(..),
                    span,
                } => {
                    let end = statements.last().map_or(span.start, |last| last.span().end);
                    Ok(SimpleBlock {
                        statements,
                        span: Span { start, end },
                    })
                }
                TokenWithSpan { span, .. } => Err(Error {
                    kind: ErrorKind::ExpectDedentOrEof,
                    span,
                }),
            }
        } else {
            let end = expect!(input, RBrace).1.end;
            Ok(SimpleBlock {
                statements,
                span: Span { start, end },
            })
        }
    }
}

impl<'s, A> Parse<'s, A> for Stylesheet<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        let statements = input.parse_statements(/* is_top_level */ true)?;
        expect!(input, Eof);
        Ok(Stylesheet {
            statements,
            span: Span {
                start: 0,
                end: input.source.len(),
            },
        })
    }
}

impl<'s, A> Parser<'s, A>
where
    A: Allocator + Clone,
{
    fn parse_declaration_value(&mut self) -> PResult<Vec<ComponentValue<'s, A>, A>> {
        let mut values = Vec::with_capacity_in(3, self.allocator.clone());
        loop {
            if matches!(
                peek!(self).token,
                Token::RBrace(..)
                    | Token::RParen(..)
                    | Token::Semicolon(..)
                    | Token::Dedent(..)
                    | Token::Linebreak(..)
                    | Token::Exclamation(..)
                    | Token::Eof(..)
            ) {
                break;
            } else {
                let value = self.parse::<ComponentValue<A>>()?;
                if let ComponentValue::SassNestingDeclaration(..) = &value
                    && matches!(self.syntax, Syntax::Scss | Syntax::Sass)
                {
                    values.push(value);
                    break;
                } else {
                    values.push(value);
                }
            }
        }
        Ok(values)
    }

    fn parse_statements(&mut self, is_top_level: bool) -> PResult<Vec<Statement<'s, A>, A>> {
        let mut statements = Vec::with_capacity_in(1, self.allocator.clone());
        loop {
            let mut is_block_element = false;
            let TokenWithSpan { token, span } = peek!(self);
            match token {
                Token::Ident(..) | Token::HashLBrace(..) | Token::AtLBraceVar(..) => {
                    match self.syntax {
                        Syntax::Css => {
                            if self.state.in_keyframes_at_rule {
                                statements.push(Statement::KeyframeBlock(self.parse()?));
                                is_block_element = true;
                            } else {
                                match self.try_parse(QualifiedRule::parse) {
                                    Ok(rule) => {
                                        statements.push(Statement::QualifiedRule(rule));
                                        is_block_element = true;
                                    }
                                    Err(error_rule) => match self.parse::<Declaration<A>>() {
                                        Ok(decl) => {
                                            if is_top_level {
                                                self.recoverable_errors.push(Error {
                                                    kind: ErrorKind::TopLevelDeclaration,
                                                    span: decl.span.clone(),
                                                });
                                            }
                                            statements.push(Statement::Declaration(decl));
                                        }
                                        Err(error_decl) => {
                                            if is_top_level {
                                                return Err(error_rule);
                                            } else {
                                                return Err(error_decl);
                                            }
                                        }
                                    },
                                }
                            }
                        }
                        Syntax::Scss | Syntax::Sass => {
                            if let Ok(sass_var_decl) =
                                self.try_parse(SassVariableDeclaration::parse)
                            {
                                statements.push(Statement::SassVariableDeclaration(sass_var_decl));
                            } else if self.state.in_keyframes_at_rule {
                                statements.push(Statement::KeyframeBlock(self.parse()?));
                                is_block_element = true;
                            } else {
                                match self.try_parse(QualifiedRule::parse) {
                                    Ok(rule) => {
                                        statements.push(Statement::QualifiedRule(rule));
                                        is_block_element = true;
                                    }
                                    Err(error_rule) => match self.parse::<Declaration<A>>() {
                                        Ok(decl) => {
                                            is_block_element = matches!(
                                                decl.value.last(),
                                                Some(ComponentValue::SassNestingDeclaration(..))
                                            );
                                            if is_top_level {
                                                self.recoverable_errors.push(Error {
                                                    kind: ErrorKind::TopLevelDeclaration,
                                                    span: decl.span.clone(),
                                                });
                                            }
                                            statements.push(Statement::Declaration(decl));
                                        }
                                        Err(error_decl) => {
                                            if is_top_level {
                                                return Err(error_rule);
                                            } else {
                                                return Err(error_decl);
                                            }
                                        }
                                    },
                                }
                            }
                        }
                        Syntax::Less => {
                            if let Ok(stmt) = self.try_parse(Parser::parse_less_qualified_rule) {
                                statements.push(stmt);
                                is_block_element = true;
                            } else if let Ok(decl) = self.try_parse(|parser| {
                                if is_top_level {
                                    Err(Error {
                                        kind: ErrorKind::TryParseError,
                                        span: bump!(parser).span,
                                    })
                                } else {
                                    parser.parse()
                                }
                            }) {
                                statements.push(Statement::Declaration(decl));
                            } else if self.state.in_keyframes_at_rule {
                                statements.push(Statement::KeyframeBlock(self.parse()?));
                                is_block_element = true;
                            } else {
                                let fn_call = self.parse::<Function<A>>()?;
                                is_block_element = matches!(
                                    fn_call.args.last(),
                                    Some(ComponentValue::LessDetachedRuleset(..))
                                );
                                statements.push(Statement::LessFunctionCall(fn_call));
                            }
                        }
                    }
                }
                Token::Dot(..) | Token::Hash(..) if self.syntax == Syntax::Less => {
                    let stmt = if let Ok(stmt) = self.try_parse(Parser::parse_less_qualified_rule) {
                        is_block_element = true;
                        stmt
                    } else if let Ok(mixin_def) = self.try_parse(LessMixinDefinition::parse) {
                        is_block_element = true;
                        Statement::LessMixinDefinition(mixin_def)
                    } else {
                        self.parse().map(Statement::LessMixinCall)?
                    };
                    statements.push(stmt);
                }
                Token::Dot(..) | Token::Hash(..) if !self.state.in_keyframes_at_rule => {
                    statements.push(Statement::QualifiedRule(self.parse()?));
                    is_block_element = true;
                }
                Token::Ampersand(..)
                | Token::LBracket(..)
                | Token::Colon(..)
                | Token::ColonColon(..)
                | Token::Bar(..)
                | Token::NumberSign(..)
                    if !self.state.in_keyframes_at_rule =>
                {
                    if self.syntax == Syntax::Less {
                        if let Ok(extend_rule) = self.try_parse(LessExtendRule::parse) {
                            statements.push(Statement::LessExtendRule(extend_rule));
                        } else {
                            statements.push(self.parse_less_qualified_rule()?);
                            is_block_element = true;
                        }
                    } else {
                        statements.push(Statement::QualifiedRule(self.parse()?));
                        is_block_element = true;
                    }
                }
                Token::Asterisk(..) if !self.state.in_keyframes_at_rule => {
                    if let Ok(decl) = self.try_parse(Declaration::parse) {
                        statements.push(Statement::Declaration(decl));
                    } else if self.syntax == Syntax::Less {
                        statements.push(self.parse_less_qualified_rule()?);
                        is_block_element = true;
                    } else {
                        statements.push(Statement::QualifiedRule(self.parse()?));
                        is_block_element = true;
                    }
                }
                Token::AtKeyword(at_keyword) => match self.syntax {
                    Syntax::Css => {
                        let at_rule = self.parse::<AtRule<A>>()?;
                        is_block_element = at_rule.block.is_some();
                        statements.push(Statement::AtRule(at_rule));
                    }
                    Syntax::Scss | Syntax::Sass => {
                        let at_keyword_name = at_keyword.ident.name();
                        match &*at_keyword_name {
                            "if" => {
                                statements.push(Statement::SassIfAtRule(self.parse()?));
                                is_block_element = true;
                            }
                            "else" => {
                                return Err(Error {
                                    kind: ErrorKind::UnexpectedSassElseAtRule,
                                    span: bump!(self).span,
                                });
                            }
                            _ => {
                                let at_rule = self.parse::<AtRule<A>>()?;
                                is_block_element = at_rule.block.is_some();
                                statements.push(Statement::AtRule(at_rule));
                            }
                        }
                    }
                    Syntax::Less => {
                        if let Ok(less_variable_declaration) =
                            self.try_parse(LessVariableDeclaration::parse)
                        {
                            is_block_element = matches!(
                                less_variable_declaration.value,
                                ComponentValue::LessDetachedRuleset(..)
                            );
                            statements.push(Statement::LessVariableDeclaration(
                                less_variable_declaration,
                            ));
                        } else if let Ok(variable_call) = self.try_parse(LessVariableCall::parse) {
                            statements.push(Statement::LessVariableCall(variable_call));
                        } else {
                            let at_rule = self.parse::<AtRule<A>>()?;
                            is_block_element = at_rule.block.is_some();
                            statements.push(Statement::AtRule(at_rule));
                        }
                    }
                },
                Token::Percent(..) if matches!(self.syntax, Syntax::Scss | Syntax::Sass) => {
                    statements.push(Statement::QualifiedRule(self.parse()?));
                    is_block_element = true;
                }
                Token::DollarVar(..) if matches!(self.syntax, Syntax::Scss | Syntax::Sass) => {
                    statements.push(Statement::SassVariableDeclaration(self.parse()?));
                }
                Token::GreaterThan(..) | Token::Plus(..) | Token::Tilde(..) | Token::BarBar(..) => {
                    if self.syntax == Syntax::Less {
                        statements.push(self.parse_less_qualified_rule()?);
                    } else {
                        statements.push(Statement::QualifiedRule(self.parse()?));
                    }
                    is_block_element = true;
                }
                Token::DollarLBraceVar(..) if self.syntax == Syntax::Less => {
                    statements.push(self.parse().map(Statement::Declaration)?);
                }
                Token::Cdo(..) | Token::Cdc(..) => {
                    bump!(self);
                    continue;
                }
                Token::At(..) if matches!(self.syntax, Syntax::Scss | Syntax::Sass) => {
                    let unknown_sass_at_rule = self.parse::<UnknownSassAtRule<A>>()?;
                    is_block_element = unknown_sass_at_rule.block.is_some();
                    statements.push(Statement::UnknownSassAtRule(Box::new_in(
                        unknown_sass_at_rule,
                        self.allocator.clone(),
                    )));
                }
                Token::Percentage(..)
                    if self.state.in_keyframes_at_rule
                        || self.state.sass_ctx & super::state::SASS_CTX_ALLOW_KEYFRAME_BLOCK
                            != 0
                        || self.state.less_ctx & super::state::LESS_CTX_ALLOW_KEYFRAME_BLOCK
                            != 0 =>
                {
                    statements.push(Statement::KeyframeBlock(self.parse()?));
                    is_block_element = true;
                }
                Token::RBrace(..) | Token::Eof(..) | Token::Dedent(..) => break,
                Token::Semicolon(..) | Token::Linebreak(..) => {
                    bump!(self);
                    continue;
                }
                _ => {
                    return Err(Error {
                        kind: if self.state.in_keyframes_at_rule {
                            ErrorKind::ExpectKeyframeBlock
                        } else {
                            ErrorKind::ExpectRule
                        },
                        span: span.clone(),
                    });
                }
            };
            if matches!(
                peek!(self).token,
                Token::RBrace(..) | Token::Eof(..) | Token::Dedent(..)
            ) {
                break;
            } else if self.syntax == Syntax::Sass {
                if is_block_element {
                    eat!(self, Linebreak);
                } else if self.options.tolerate_semicolon_in_sass {
                    if let Some((_, span)) = eat!(self, Semicolon) {
                        self.recoverable_errors.push(Error {
                            kind: ErrorKind::UnexpectedSemicolonInSass,
                            span,
                        });
                    }
                } else {
                    expect!(self, Linebreak);
                }
            } else if is_block_element {
                eat!(self, Semicolon);
            } else {
                expect!(self, Semicolon);
            }
        }
        Ok(statements)
    }
}
