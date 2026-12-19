use super::Parser;
use crate::{Parse, ast::*, error::PResult};
use std::alloc::Allocator;

// https://www.w3.org/TR/css-color-5/#at-profile
impl<'s, A> Parse<'s, A> for ColorProfilePrelude<'s, A>
where
    A: Allocator + Clone,
{
    fn parse(input: &mut Parser<'s, A>) -> PResult<Self> {
        match input.parse_dashed_ident()? {
            InterpolableIdent::Literal(ident) if ident.name.eq_ignore_ascii_case("device-cmyk") => {
                Ok(ColorProfilePrelude::DeviceCmyk(ident))
            }
            ident => Ok(ColorProfilePrelude::DashedIdent(ident)),
        }
    }
}
