use super::Parser;
use std::{
    alloc::Allocator,
    mem,
    ops::{Deref, DerefMut},
};

#[derive(Clone, Debug, Default)]
pub(super) struct ParserState {
    pub(super) qualified_rule_ctx: Option<QualifiedRuleContext>,
    pub(super) sass_ctx: u8,
    pub(super) less_ctx: u8,
    pub(super) in_keyframes_at_rule: bool,
}

#[derive(Clone, Debug)]
pub(super) enum QualifiedRuleContext {
    Selector,
    DeclarationName,
    DeclarationValue,
}

pub(super) const SASS_CTX_IN_FUNCTION: u8 = 1;
pub(super) const SASS_CTX_ALLOW_DIV: u8 = 2;
pub(super) const SASS_CTX_ALLOW_KEYFRAME_BLOCK: u8 = 4;
pub(super) const SASS_CTX_IN_PARENS: u8 = 8;

pub(super) const LESS_CTX_ALLOW_DIV: u8 = 1;
pub(super) const LESS_CTX_ALLOW_KEYFRAME_BLOCK: u8 = 2;

impl<'s, A> Parser<'s, A>
where
    A: Allocator,
{
    pub(super) fn with_state(&mut self, state: ParserState) -> WithState<'s, '_, A> {
        let original_state = mem::replace(&mut self.state, state);
        WithState {
            parser: self,
            original_state,
        }
    }
}

pub(super) struct WithState<'s, 'p, A>
where
    A: Allocator,
{
    parser: &'p mut Parser<'s, A>,
    original_state: ParserState,
}

impl<'s, 'p, A> Deref for WithState<'s, 'p, A>
where
    A: Allocator,
{
    type Target = Parser<'s, A>;

    fn deref(&self) -> &Self::Target {
        self.parser
    }
}

impl<'s, 'p, A> DerefMut for WithState<'s, 'p, A>
where
    A: Allocator,
{
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.parser
    }
}

impl<'s, 'p, A> Drop for WithState<'s, 'p, A>
where
    A: Allocator,
{
    fn drop(&mut self) {
        mem::swap(&mut self.parser.state, &mut self.original_state);
    }
}
