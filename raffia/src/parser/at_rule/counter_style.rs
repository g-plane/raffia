use super::Parser;
use crate::{
    ast::*,
    error::{Error, ErrorKind, PResult},
    util,
};
use std::alloc::Allocator;

// https://www.w3.org/TR/css-counter-styles-3/#the-counter-style-rule
impl<'s, A> Parser<'s, A>
where
    A: Allocator + Clone,
{
    pub(super) fn parse_counter_style_prelude(&mut self) -> PResult<InterpolableIdent<'s, A>> {
        let ident = self.parse()?;
        if let InterpolableIdent::Literal(ident) = &ident
            && (util::is_css_wide_keyword(&ident.name) || ident.name.eq_ignore_ascii_case("none"))
        {
            self.recoverable_errors.push(Error {
                kind: ErrorKind::CSSWideKeywordDisallowed,
                span: ident.span.clone(),
            });
        }
        Ok(ident)
    }
}
