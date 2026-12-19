//! All kinds of AST nodes are here.

#[cfg(feature = "serialize")]
use crate::ser::{serialize_box, serialize_opt_vec, serialize_vec};
use crate::{pos::Span, tokenizer::TokenWithSpan};
#[cfg(feature = "variant_helpers")]
use raffia_macro::EnumAsIs;
#[cfg(feature = "span_ignored_eq")]
use raffia_macro::SpanIgnoredEq;
use raffia_macro::Spanned;
#[cfg(feature = "serialize")]
use serde::Serialize;
use std::{
    alloc::{Allocator, Global},
    borrow::Cow,
};

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AnPlusB {
    pub a: i32,
    pub b: i32,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Apply<'s, A = Global>
where
    A: Allocator,
{
    Ident(Ident<'s>),
    Function(Function<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AtRule<'s, A = Global>
where
    A: Allocator,
{
    pub name: Ident<'s>,
    pub prelude: Option<AtRulePrelude<'s, A>>,
    pub block: Option<SimpleBlock<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum AtRulePrelude<'s, A = Global>
where
    A: Allocator,
{
    Apply(Apply<'s, A>),
    Charset(Str<'s>),
    ColorProfile(ColorProfilePrelude<'s, A>),
    Container(ContainerPrelude<'s, A>),
    CounterStyle(InterpolableIdent<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    CustomMedia(Box<CustomMedia<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    CustomSelector(Box<CustomSelectorPrelude<'s, A>, A>),
    Document(DocumentPrelude<'s, A>),
    FontFeatureValues(FontFamilyName<'s, A>),
    FontPaletteValues(InterpolableIdent<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Function(Box<FunctionSignature<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Import(Box<ImportPrelude<'s, A>, A>),
    Keyframes(KeyframesName<'s, A>),
    Layer(LayerNames<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessImport(Box<LessImportPrelude<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessPlugin(Box<LessPlugin<'s, A>, A>),
    Media(MediaQueryList<'s, A>),
    Mixin(Mixin<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Namespace(Box<NamespacePrelude<'s, A>, A>),
    Nest(SelectorList<'s, A>),
    Page(PageSelectorList<'s, A>),
    PositionTry(InterpolableIdent<'s, A>),
    Property(InterpolableIdent<'s, A>),
    SassAtRoot(SassAtRoot<'s, A>),
    SassContent(SassContent<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassEach(Box<SassEach<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassExpr(Box<ComponentValue<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassExtend(Box<SassExtend<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassFor(Box<SassFor<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassForward(Box<SassForward<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassFunction(Box<SassFunction<'s, A>, A>),
    SassImport(SassImportPrelude<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassInclude(Box<SassInclude<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassMixin(Box<SassMixin<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassUse(Box<SassUse<'s, A>, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Scope(Box<ScopePrelude<'s, A>, A>),
    ScrollTimeline(InterpolableIdent<'s, A>),
    Supports(SupportsCondition<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Unknown(Box<UnknownAtRulePrelude<'s, A>, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AttributeSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: WqName<'s, A>,
    pub matcher: Option<AttributeSelectorMatcher>,
    pub value: Option<AttributeSelectorValue<'s, A>>,
    pub modifier: Option<AttributeSelectorModifier<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AttributeSelectorMatcher {
    pub kind: AttributeSelectorMatcherKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum AttributeSelectorMatcherKind {
    /// `=`
    Exact,
    /// `~=`
    MatchWord,
    /// `|=`
    ExactOrPrefixThenHyphen,
    /// `^=`
    Prefix,
    /// `$=`
    Suffix,
    /// `*=`
    Substring,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AttributeSelectorModifier<'s, A = Global>
where
    A: Allocator,
{
    pub ident: InterpolableIdent<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum AttributeSelectorValue<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    Str(InterpolableStr<'s, A>),
    Percentage(Percentage<'s>),
    LessEscapedStr(LessEscapedStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct BracketBlock<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub value: Vec<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Calc<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<ComponentValue<'s, A>, A>,
    pub op: CalcOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CalcOperator {
    pub kind: CalcOperatorKind,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum CalcOperatorKind {
    Plus,
    Minus,
    Multiply,
    Division,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ClassSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ColorProfilePrelude<'s, A = Global>
where
    A: Allocator,
{
    DashedIdent(InterpolableIdent<'s, A>),
    DeviceCmyk(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Combinator {
    pub kind: CombinatorKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum CombinatorKind {
    /// ` `
    Descendant,
    /// `+`
    NextSibling,
    /// `>`
    Child,
    /// `~`
    LaterSibling,
    /// `||`
    Column,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ComplexSelector<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub children: Vec<ComplexSelectorChild<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ComplexSelectorChild<'s, A = Global>
where
    A: Allocator,
{
    CompoundSelector(CompoundSelector<'s, A>),
    Combinator(Combinator),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ComponentValue<'s, A = Global>
where
    A: Allocator,
{
    BracketBlock(BracketBlock<'s, A>),
    Calc(Calc<'s, A>),
    Delimiter(Delimiter),
    Dimension(Dimension<'s>),
    Function(Function<'s, A>),
    HexColor(HexColor<'s>),
    IdSelector(IdSelector<'s, A>),
    ImportantAnnotation(ImportantAnnotation<'s>),
    InterpolableIdent(InterpolableIdent<'s, A>),
    InterpolableStr(InterpolableStr<'s, A>),
    LayerName(LayerName<'s, A>),
    LessBinaryOperation(LessBinaryOperation<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessCondition(Box<LessCondition<'s, A>, A>),
    LessDetachedRuleset(LessDetachedRuleset<'s, A>),
    LessEscapedStr(LessEscapedStr<'s>),
    LessJavaScriptSnippet(LessJavaScriptSnippet<'s>),
    LessList(LessList<'s, A>),
    LessMixinCall(LessMixinCall<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessNamespaceValue(Box<LessNamespaceValue<'s, A>, A>),
    LessNegativeValue(LessNegativeValue<'s, A>),
    LessParenthesizedOperation(LessParenthesizedOperation<'s, A>),
    LessPercentKeyword(LessPercentKeyword),
    LessPropertyVariable(LessPropertyVariable<'s>),
    LessVariable(LessVariable<'s>),
    LessVariableVariable(LessVariableVariable<'s>),
    Number(Number<'s>),
    Percentage(Percentage<'s>),
    Ratio(Ratio<'s>),
    SassArbitraryArgument(SassArbitraryArgument<'s, A>),
    SassBinaryExpression(SassBinaryExpression<'s, A>),
    SassKeywordArgument(SassKeywordArgument<'s, A>),
    SassList(SassList<'s, A>),
    SassMap(SassMap<'s, A>),
    SassQualifiedName(SassQualifiedName<'s>),
    SassNestingDeclaration(SassNestingDeclaration<'s, A>),
    SassParenthesizedExpression(SassParenthesizedExpression<'s, A>),
    SassParentSelector(NestingSelector<'s, A>),
    SassUnaryExpression(SassUnaryExpression<'s, A>),
    SassVariable(SassVariable<'s>),
    Syntax(Syntax<'s, A>),
    TokenWithSpan(TokenWithSpan<'s>),
    UnicodeRange(UnicodeRange<'s>),
    Url(Url<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ComponentValues<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub values: Vec<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CompoundSelector<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub children: Vec<SimpleSelector<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CompoundSelectorList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<CompoundSelector<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<ContainerConditionKind<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ContainerConditionKind<'s, A = Global>
where
    A: Allocator,
{
    QueryInParens(QueryInParens<'s, A>),
    And(ContainerConditionAnd<'s, A>),
    Or(ContainerConditionOr<'s, A>),
    Not(ContainerConditionNot<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerConditionAnd<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub query_in_parens: QueryInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerConditionNot<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub query_in_parens: QueryInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerConditionOr<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub query_in_parens: QueryInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerPrelude<'s, A = Global>
where
    A: Allocator,
{
    pub name: Option<InterpolableIdent<'s, A>>,
    pub condition: ContainerCondition<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum CssType<'s, A = Global>
where
    A: Allocator,
{
    SyntaxComponent(SyntaxComponent<'s>),
    Type(Function<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomMedia<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub value: CustomMediaValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum CustomMediaValue<'s, A = Global>
where
    A: Allocator,
{
    MediaQueryList(MediaQueryList<'s, A>),
    True(Ident<'s>),
    False(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomSelector<'s, A = Global>
where
    A: Allocator,
{
    pub prefix_arg: Option<CustomSelectorArg<'s>>,
    pub name: Ident<'s>,
    pub args: Option<CustomSelectorArgs<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomSelectorArg<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomSelectorArgs<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<CustomSelectorArg<'s>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomSelectorPrelude<'s, A = Global>
where
    A: Allocator,
{
    pub custom_selector: CustomSelector<'s, A>,
    pub selector: SelectorList<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Declaration<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub name_prefix: Option<char>,
    pub name_suffix: Option<char>,
    pub colon_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub value: Vec<ComponentValue<'s, A>, A>,
    pub important: Option<ImportantAnnotation<'s>>,
    pub less_property_merge: Option<LessPropertyMerge>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Delimiter {
    pub kind: DelimiterKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum DelimiterKind {
    Comma,
    Solidus,
    Semicolon,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Dimension<'s> {
    pub value: Number<'s>,
    pub unit: Ident<'s>,
    pub kind: DimensionKind,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum DimensionKind {
    Length,
    Angle,
    Duration,
    Frequency,
    Resolution,
    Flex,
    Unknown,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct DocumentPrelude<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub matchers: Vec<DocumentPreludeMatcher<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum DocumentPreludeMatcher<'s, A = Global>
where
    A: Allocator,
{
    Url(Url<'s, A>),
    Function(Function<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum FontFamilyName<'s, A = Global>
where
    A: Allocator,
{
    Str(InterpolableStr<'s, A>),
    Unquoted(UnquotedFontFamilyName<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Function<'s, A = Global>
where
    A: Allocator,
{
    pub name: FunctionName<'s, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum FunctionName<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassQualifiedName(Box<SassQualifiedName<'s>, A>),
    LessListFunction(LessListFunction),
    LessFormatFunction(LessFormatFunction),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionParam<'s, A = Global>
where
    A: Allocator,
{
    pub name: Ident<'s>,
    pub ty: Option<CssType<'s, A>>,
    pub default_value: Option<FunctionParamDefaultValue<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionParamDefaultValue<'s, A = Global>
where
    A: Allocator,
{
    pub colon_span: Span,
    pub value: Option<ComponentValue<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionReturnType<'s, A = Global>
where
    A: Allocator,
{
    pub ty: CssType<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionSignature<'s, A = Global>
where
    A: Allocator,
{
    pub name: Ident<'s>,
    pub open_paren_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub params: Vec<FunctionParam<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub param_comma_spans: Vec<Span, A>,
    pub close_paren_span: Span,
    pub returns: Option<FunctionReturnType<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct HexColor<'s> {
    pub value: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Ident<'s> {
    pub name: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ImportPrelude<'s, A = Global>
where
    A: Allocator,
{
    pub href: ImportPreludeHref<'s, A>,
    pub layer: Option<ImportPreludeLayer<'s, A>>,
    pub supports: Option<ImportPreludeSupports<'s, A>>,
    pub media: Option<MediaQueryList<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ImportPreludeHref<'s, A = Global>
where
    A: Allocator,
{
    Str(InterpolableStr<'s, A>),
    Url(Url<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ImportPreludeLayer<'s, A = Global>
where
    A: Allocator,
{
    Empty(Ident<'s>),
    WithName(Function<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ImportPreludeSupports<'s, A = Global>
where
    A: Allocator,
{
    pub kind: ImportPreludeSupportsKind<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ImportPreludeSupportsKind<'s, A = Global>
where
    A: Allocator,
{
    SupportsCondition(SupportsCondition<'s, A>),
    Declaration(Declaration<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum InterpolableIdent<'s, A = Global>
where
    A: Allocator,
{
    Literal(Ident<'s>),
    SassInterpolated(SassInterpolatedIdent<'s, A>),
    LessInterpolated(LessInterpolatedIdent<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct InterpolableIdentStaticPart<'s> {
    pub value: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum InterpolableStr<'s, A = Global>
where
    A: Allocator,
{
    Literal(Str<'s>),
    SassInterpolated(SassInterpolatedStr<'s, A>),
    LessInterpolated(LessInterpolatedStr<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct InterpolableStrStaticPart<'s> {
    pub value: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct InterpolableUrlStaticPart<'s> {
    pub value: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct IdSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ImportantAnnotation<'s> {
    pub ident: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct KeyframeBlock<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<KeyframeSelector<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum KeyframeSelector<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    Percentage(Percentage<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum KeyframesName<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    Str(InterpolableStr<'s, A>),
    LessVariable(LessVariable<'s>),
    LessEscapedStr(LessEscapedStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LanguageRange<'s, A = Global>
where
    A: Allocator,
{
    Str(InterpolableStr<'s, A>),
    Ident(InterpolableIdent<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LanguageRangeList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub ranges: Vec<LanguageRange<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LayerName<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub idents: Vec<InterpolableIdent<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LayerNames<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub names: Vec<LayerName<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessBinaryCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<LessCondition<'s, A>, A>,
    pub op: LessBinaryConditionOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<LessCondition<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessBinaryConditionOperator {
    pub kind: LessBinaryConditionOperatorKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum LessBinaryConditionOperatorKind {
    GreaterThan,
    GreaterThanOrEqual,
    LessThan,
    LessThanOrEqual,
    Equal,
    EqualOrGreaterThan,
    EqualOrLessThan,
    And,
    Or,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessBinaryOperation<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<ComponentValue<'s, A>, A>,
    pub op: LessOperationOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessCondition<'s, A = Global>
where
    A: Allocator,
{
    Binary(LessBinaryCondition<'s, A>),
    Negated(LessNegatedCondition<'s, A>),
    Parenthesized(LessParenthesizedCondition<'s, A>),
    Value(ComponentValue<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessConditionalQualifiedRule<'s, A = Global>
where
    A: Allocator,
{
    pub selector: SelectorList<'s, A>,
    pub guard: LessConditions<'s, A>,
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessConditions<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<LessCondition<'s, A>, A>,
    pub when_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessDetachedRuleset<'s, A = Global>
where
    A: Allocator,
{
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessEscapedStr<'s> {
    pub str: Str<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessExtend<'s, A = Global>
where
    A: Allocator,
{
    pub selector: ComplexSelector<'s, A>,
    pub all: Option<Ident<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessExtendList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<LessExtend<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessExtendRule<'s, A = Global>
where
    A: Allocator,
{
    pub nesting_selector: NestingSelector<'s, A>,
    pub name_of_extend: Ident<'s>,
    pub extend: LessExtendList<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessFormatFunction {
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessImportOptions<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub names: Vec<Ident<'s>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessImportPrelude<'s, A = Global>
where
    A: Allocator,
{
    pub href: ImportPreludeHref<'s, A>,
    pub options: LessImportOptions<'s, A>,
    pub media: Option<MediaQueryList<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessInterpolatedIdent<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<LessInterpolatedIdentElement<'s>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessInterpolatedIdentElement<'s> {
    Variable(LessVariableInterpolation<'s>),
    Property(LessPropertyInterpolation<'s>),
    Static(InterpolableIdentStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessInterpolatedStr<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<LessInterpolatedStrElement<'s>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessInterpolatedStrElement<'s> {
    Variable(LessVariableInterpolation<'s>),
    Property(LessPropertyInterpolation<'s>),
    Static(InterpolableStrStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessJavaScriptSnippet<'s> {
    pub code: &'s str,
    pub raw: &'s str,
    pub escaped: bool,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<ComponentValue<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_opt_vec"))]
    pub comma_spans: Option<Vec<Span, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessListFunction {
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessLookup<'s> {
    pub name: Option<LessLookupName<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessLookupName<'s> {
    LessVariable(LessVariable<'s>),
    LessVariableVariable(LessVariableVariable<'s>),
    LessPropertyVariable(LessPropertyVariable<'s>),
    Ident(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessLookups<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub lookups: Vec<LessLookup<'s>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinArgument<'s, A = Global>
where
    A: Allocator,
{
    Named(LessMixinNamedArgument<'s, A>),
    Value(ComponentValue<'s, A>),
    Variadic(LessMixinVariadicArgument<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinArguments<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<LessMixinArgument<'s, A>, A>,
    pub is_comma_separated: bool,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub separator_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinCall<'s, A = Global>
where
    A: Allocator,
{
    pub callee: LessMixinCallee<'s, A>,
    pub args: Option<LessMixinArguments<'s, A>>,
    pub important: Option<ImportantAnnotation<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinCallee<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub children: Vec<LessMixinCalleeChild<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinCalleeChild<'s, A = Global>
where
    A: Allocator,
{
    pub name: LessMixinName<'s, A>,
    pub combinator: Option<Combinator>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinDefinition<'s, A = Global>
where
    A: Allocator,
{
    pub name: LessMixinName<'s, A>,
    pub params: LessMixinParameters<'s, A>,
    pub guard: Option<LessConditions<'s, A>>,
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinName<'s, A = Global>
where
    A: Allocator,
{
    ClassSelector(ClassSelector<'s, A>),
    IdSelector(IdSelector<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinNamedArgument<'s, A = Global>
where
    A: Allocator,
{
    pub name: LessMixinParameterName<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinNamedParameter<'s, A = Global>
where
    A: Allocator,
{
    pub name: LessMixinParameterName<'s>,
    pub value: Option<LessMixinNamedParameterDefaultValue<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinNamedParameterDefaultValue<'s, A = Global>
where
    A: Allocator,
{
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinParameter<'s, A = Global>
where
    A: Allocator,
{
    Named(LessMixinNamedParameter<'s, A>),
    Unnamed(LessMixinUnnamedParameter<'s, A>),
    Variadic(LessMixinVariadicParameter<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinParameters<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub params: Vec<LessMixinParameter<'s, A>, A>,
    pub is_comma_separated: bool,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub separator_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinParameterName<'s> {
    Variable(LessVariable<'s>),
    PropertyVariable(LessPropertyVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinUnnamedParameter<'s, A = Global>
where
    A: Allocator,
{
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinVariadicArgument<'s> {
    pub name: LessMixinParameterName<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinVariadicParameter<'s> {
    pub name: Option<LessMixinParameterName<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessNamespaceValue<'s, A = Global>
where
    A: Allocator,
{
    pub callee: LessNamespaceValueCallee<'s, A>,
    pub lookups: LessLookups<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessNamespaceValueCallee<'s, A = Global>
where
    A: Allocator,
{
    LessMixinCall(LessMixinCall<'s, A>),
    LessVariable(LessVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessNegatedCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub condition: Box<LessCondition<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessNegativeValue<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub value: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessOperationOperator {
    pub kind: LessOperationOperatorKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum LessOperationOperatorKind {
    Multiply,
    Division,
    Plus,
    Minus,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessParenthesizedCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub condition: Box<LessCondition<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessParenthesizedOperation<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub operation: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessPercentKeyword {
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessPlugin<'s, A = Global>
where
    A: Allocator,
{
    pub path: LessPluginPath<'s, A>,
    pub args: Option<TokenSeq<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessPluginPath<'s, A = Global>
where
    A: Allocator,
{
    Str(Str<'s>),
    Url(Url<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessPropertyInterpolation<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessPropertyMerge {
    pub kind: LessPropertyMergeKind,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum LessPropertyMergeKind {
    Comma,
    Space,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessPropertyVariable<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessVariable<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessVariableCall<'s> {
    pub variable: LessVariable<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessVariableDeclaration<'s, A = Global>
where
    A: Allocator,
{
    pub name: LessVariable<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessVariableInterpolation<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessVariableVariable<'s> {
    pub variable: LessVariable<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaAnd<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub media_in_parens: MediaInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<MediaConditionKind<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaConditionAfterMediaType<'s, A = Global>
where
    A: Allocator,
{
    pub and: Ident<'s>,
    pub condition: MediaCondition<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaConditionKind<'s, A = Global>
where
    A: Allocator,
{
    MediaInParens(MediaInParens<'s, A>),
    And(MediaAnd<'s, A>),
    Or(MediaOr<'s, A>),
    Not(MediaNot<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaFeature<'s, A = Global>
where
    A: Allocator,
{
    Plain(MediaFeaturePlain<'s, A>),
    Boolean(MediaFeatureBoolean<'s, A>),
    Range(MediaFeatureRange<'s, A>),
    RangeInterval(MediaFeatureRangeInterval<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureComparison {
    pub kind: MediaFeatureComparisonKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum MediaFeatureComparisonKind {
    LessThan,
    LessThanOrEqual,
    GreaterThan,
    GreaterThanOrEqual,
    Equal,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaFeatureName<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    SassVariable(SassVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureBoolean<'s, A = Global>
where
    A: Allocator,
{
    pub name: MediaFeatureName<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeaturePlain<'s, A = Global>
where
    A: Allocator,
{
    pub name: MediaFeatureName<'s, A>,
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureRange<'s, A = Global>
where
    A: Allocator,
{
    pub left: ComponentValue<'s, A>,
    pub comparison: MediaFeatureComparison,
    pub right: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureRangeInterval<'s, A = Global>
where
    A: Allocator,
{
    pub left: ComponentValue<'s, A>,
    pub left_comparison: MediaFeatureComparison,
    pub name: MediaFeatureName<'s, A>,
    pub right_comparison: MediaFeatureComparison,
    pub right: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaInParens<'s, A = Global>
where
    A: Allocator,
{
    pub kind: MediaInParensKind<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaInParensKind<'s, A = Global>
where
    A: Allocator,
{
    MediaCondition(MediaCondition<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    MediaFeature(Box<MediaFeature<'s, A>, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaNot<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub media_in_parens: MediaInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaOr<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub media_in_parens: MediaInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaQuery<'s, A = Global>
where
    A: Allocator,
{
    ConditionOnly(MediaCondition<'s, A>),
    WithType(MediaQueryWithType<'s, A>),
    Function(Function<'s, A>),
    LessVariable(LessVariable<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessNamespaceValue(Box<LessNamespaceValue<'s, A>, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaQueryList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub queries: Vec<MediaQuery<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaQueryWithType<'s, A = Global>
where
    A: Allocator,
{
    pub modifier: Option<Ident<'s>>,
    pub media_type: InterpolableIdent<'s, A>,
    pub condition: Option<MediaConditionAfterMediaType<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Mixin<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    FunctionSignature(Box<FunctionSignature<'s, A>, A>),
    Ident(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NamespacePrelude<'s, A = Global>
where
    A: Allocator,
{
    pub prefix: Option<InterpolableIdent<'s, A>>,
    pub uri: NamespacePreludeUri<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum NamespacePreludeUri<'s, A = Global>
where
    A: Allocator,
{
    Str(InterpolableStr<'s, A>),
    Url(Url<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NestingSelector<'s, A = Global>
where
    A: Allocator,
{
    pub suffix: Option<InterpolableIdent<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NsPrefix<'s, A = Global>
where
    A: Allocator,
{
    pub kind: Option<NsPrefixKind<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum NsPrefixKind<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    Universal(NsPrefixUniversal),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NsPrefixUniversal {
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Nth<'s, A = Global>
where
    A: Allocator,
{
    pub index: NthIndex<'s>,
    pub matcher: Option<NthMatcher<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum NthIndex<'s> {
    Odd(Ident<'s>),
    Even(Ident<'s>),
    Integer(Number<'s>),
    AnPlusB(AnPlusB),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NthMatcher<'s, A = Global>
where
    A: Allocator,
{
    pub selector: Option<SelectorList<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Number<'s> {
    pub value: f32,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PageSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: Option<InterpolableIdent<'s, A>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub pseudo: Vec<PseudoPage<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PageSelectorList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<PageSelector<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Percentage<'s> {
    pub value: Number<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoClassSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub arg: Option<PseudoClassSelectorArg<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoClassSelectorArg<'s, A = Global>
where
    A: Allocator,
{
    pub kind: PseudoClassSelectorArgKind<'s, A>,
    pub l_paren: Span,
    pub r_paren: Span,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum PseudoClassSelectorArgKind<'s, A = Global>
where
    A: Allocator,
{
    CompoundSelector(CompoundSelector<'s, A>),
    CompoundSelectorList(CompoundSelectorList<'s, A>),
    Ident(InterpolableIdent<'s, A>),
    LanguageRangeList(LanguageRangeList<'s, A>),
    Nth(Nth<'s, A>),
    Number(Number<'s>),
    RelativeSelectorList(RelativeSelectorList<'s, A>),
    SelectorList(SelectorList<'s, A>),
    LessExtendList(LessExtendList<'s, A>),
    TokenSeq(TokenSeq<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoElementSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub arg: Option<PseudoElementSelectorArg<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoElementSelectorArg<'s, A = Global>
where
    A: Allocator,
{
    pub kind: PseudoElementSelectorArgKind<'s, A>,
    pub l_paren: Span,
    pub r_paren: Span,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum PseudoElementSelectorArgKind<'s, A = Global>
where
    A: Allocator,
{
    CompoundSelector(CompoundSelector<'s, A>),
    Ident(InterpolableIdent<'s, A>),
    TokenSeq(TokenSeq<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoPage<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct QualifiedRule<'s, A = Global>
where
    A: Allocator,
{
    pub selector: SelectorList<'s, A>,
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct QueryInParens<'s, A = Global>
where
    A: Allocator,
{
    pub kind: QueryInParensKind<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum QueryInParensKind<'s, A = Global>
where
    A: Allocator,
{
    ContainerCondition(ContainerCondition<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SizeFeature(Box<MediaFeature<'s, A>, A>),
    StyleQuery(StyleQuery<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    ScrollState(Box<MediaFeature<'s, A>, A>),
    Anchored(StyleQuery<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Ratio<'s> {
    pub numerator: Number<'s>,
    pub solidus_span: Span,
    pub denominator: Number<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct RelativeSelector<'s, A = Global>
where
    A: Allocator,
{
    pub combinator: Option<Combinator>,
    pub complex_selector: ComplexSelector<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct RelativeSelectorList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<RelativeSelector<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassArbitraryArgument<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub value: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassArbitraryParameter<'s> {
    pub name: SassVariable<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassAtRoot<'s, A = Global>
where
    A: Allocator,
{
    pub kind: SassAtRootKind<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassAtRootKind<'s, A = Global>
where
    A: Allocator,
{
    Selector(SelectorList<'s, A>),
    Query(SassAtRootQuery<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassAtRootQuery<'s, A = Global>
where
    A: Allocator,
{
    pub modifier: SassAtRootQueryModifier,
    pub colon_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    /// space-separated rule names
    pub rules: Vec<SassAtRootQueryRule<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassAtRootQueryModifier {
    pub kind: SassAtRootQueryModifierKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum SassAtRootQueryModifierKind {
    With,
    Without,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassAtRootQueryRule<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    Str(InterpolableStr<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassBinaryExpression<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<ComponentValue<'s, A>, A>,
    pub op: SassBinaryOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassBinaryOperator {
    pub kind: SassBinaryOperatorKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum SassBinaryOperatorKind {
    Multiply,
    Division,
    Modulo,
    Plus,
    Minus,
    GreaterThan,
    GreaterThanOrEqual,
    LessThan,
    LessThanOrEqual,
    EqualsEquals,
    ExclamationEquals,
    And,
    Or,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassConditionalClause<'s, A = Global>
where
    A: Allocator,
{
    pub condition: ComponentValue<'s, A>,
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassContent<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<ComponentValue<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassEach<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub bindings: Vec<SassVariable<'s>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub in_span: Span,
    pub expr: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassExtend<'s, A = Global>
where
    A: Allocator,
{
    pub selectors: CompoundSelectorList<'s, A>,
    pub optional: Option<SassFlag<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassFlag<'s> {
    pub keyword: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassFor<'s, A = Global>
where
    A: Allocator,
{
    pub binding: SassVariable<'s>,
    pub from_span: Span,
    pub start: ComponentValue<'s, A>,
    pub end: ComponentValue<'s, A>,
    pub boundary: SassForBoundary,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassForBoundary {
    pub kind: SassForBoundaryKind,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum SassForBoundaryKind {
    Inclusive,
    Exclusive,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassForward<'s, A = Global>
where
    A: Allocator,
{
    pub path: InterpolableStr<'s, A>,
    pub prefix: Option<SassForwardPrefix<'s>>,
    pub visibility: Option<SassForwardVisibility<'s, A>>,
    pub config: Option<SassModuleConfig<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassForwardMember<'s> {
    Ident(Ident<'s>),
    Variable(SassVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassForwardPrefix<'s> {
    pub as_span: Span,
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassForwardVisibility<'s, A = Global>
where
    A: Allocator,
{
    pub modifier: SassForwardVisibilityModifier,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub members: Vec<SassForwardMember<'s>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassForwardVisibilityModifier {
    pub kind: SassForwardVisibilityModifierKind,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum SassForwardVisibilityModifierKind {
    Hide,
    Show,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassFunction<'s, A = Global>
where
    A: Allocator,
{
    pub name: Ident<'s>,
    pub parameters: SassParameters<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassIfAtRule<'s, A = Global>
where
    A: Allocator,
{
    pub if_clause: SassConditionalClause<'s, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub else_if_clauses: Vec<SassConditionalClause<'s, A>, A>,
    pub else_clause: Option<SimpleBlock<'s, A>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub else_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassImportPrelude<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub paths: Vec<Str<'s>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInclude<'s, A = Global>
where
    A: Allocator,
{
    pub name: FunctionName<'s, A>,
    pub arguments: Option<SassIncludeArgs<'s, A>>,
    pub content_block_params: Option<SassIncludeContentBlockParams<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassIncludeArgs<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<ComponentValue<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassIncludeContentBlockParams<'s, A = Global>
where
    A: Allocator,
{
    pub using_span: Span,
    pub params: SassParameters<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInterpolatedIdent<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<SassInterpolatedIdentElement<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassInterpolatedIdentElement<'s, A = Global>
where
    A: Allocator,
{
    Expression(ComponentValue<'s, A>),
    Static(InterpolableIdentStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInterpolatedStr<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<SassInterpolatedStrElement<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassInterpolatedStrElement<'s, A = Global>
where
    A: Allocator,
{
    Expression(ComponentValue<'s, A>),
    Static(InterpolableStrStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInterpolatedUrl<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<SassInterpolatedUrlElement<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassInterpolatedUrlElement<'s, A = Global>
where
    A: Allocator,
{
    Expression(ComponentValue<'s, A>),
    Static(InterpolableUrlStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassKeywordArgument<'s, A = Global>
where
    A: Allocator,
{
    pub name: SassVariable<'s>,
    pub colon_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub value: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<ComponentValue<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_opt_vec"))]
    pub comma_spans: Option<Vec<Span, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassMap<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub items: Vec<SassMapItem<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassMapItem<'s, A = Global>
where
    A: Allocator,
{
    pub key: ComponentValue<'s, A>,
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassMixin<'s, A = Global>
where
    A: Allocator,
{
    pub name: Ident<'s>,
    pub parameters: Option<SassParameters<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassModuleConfig<'s, A = Global>
where
    A: Allocator,
{
    pub with_span: Span,
    pub lparen_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub items: Vec<SassModuleConfigItem<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassModuleConfigItem<'s, A = Global>
where
    A: Allocator,
{
    pub variable: SassVariable<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub flags: Vec<SassFlag<'s>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassModuleMemberName<'s> {
    Ident(Ident<'s>),
    Variable(SassVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassNestingDeclaration<'s, A = Global>
where
    A: Allocator,
{
    pub block: SimpleBlock<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParameter<'s, A = Global>
where
    A: Allocator,
{
    pub name: SassVariable<'s>,
    pub default_value: Option<SassParameterDefaultValue<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParameterDefaultValue<'s, A = Global>
where
    A: Allocator,
{
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParameters<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub params: Vec<SassParameter<'s, A>, A>,
    pub arbitrary_param: Option<SassArbitraryParameter<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParenthesizedExpression<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub expr: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassPlaceholderSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassQualifiedName<'s> {
    pub module: Ident<'s>,
    pub member: SassModuleMemberName<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassUnaryExpression<'s, A = Global>
where
    A: Allocator,
{
    pub op: SassUnaryOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub expr: Box<ComponentValue<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassUnaryOperator {
    pub kind: SassUnaryOperatorKind,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum SassUnaryOperatorKind {
    Plus,
    Minus,
    Not,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassUnnamedNamespace {
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassUse<'s, A = Global>
where
    A: Allocator,
{
    pub path: InterpolableStr<'s, A>,
    pub namespace: Option<SassUseNamespace<'s>>,
    pub config: Option<SassModuleConfig<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassUseNamespace<'s> {
    pub as_span: Span,
    pub kind: SassUseNamespaceKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassUseNamespaceKind<'s> {
    Named(Ident<'s>),
    Unnamed(SassUnnamedNamespace),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassVariable<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassVariableDeclaration<'s, A = Global>
where
    A: Allocator,
{
    pub namespace: Option<Ident<'s>>,
    pub name: SassVariable<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub flags: Vec<SassFlag<'s>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ScopeEnd<'s, A = Global>
where
    A: Allocator,
{
    pub to_span: Span,
    pub lparen_span: Span,
    pub selector: SelectorList<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ScopePrelude<'s, A = Global>
where
    A: Allocator,
{
    StartOnly(ScopeStart<'s, A>),
    EndOnly(ScopeEnd<'s, A>),
    Both(ScopeStartWithEnd<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ScopeStart<'s, A = Global>
where
    A: Allocator,
{
    pub selector: SelectorList<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ScopeStartWithEnd<'s, A = Global>
where
    A: Allocator,
{
    pub start: ScopeStart<'s, A>,
    pub end: ScopeEnd<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SelectorList<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<ComplexSelector<'s, A>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SimpleBlock<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub statements: Vec<Statement<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SimpleSelector<'s, A = Global>
where
    A: Allocator,
{
    Class(ClassSelector<'s, A>),
    Id(IdSelector<'s, A>),
    Type(TypeSelector<'s, A>),
    Attribute(AttributeSelector<'s, A>),
    PseudoClass(PseudoClassSelector<'s, A>),
    PseudoElement(PseudoElementSelector<'s, A>),
    Nesting(NestingSelector<'s, A>),
    SassPlaceholder(SassPlaceholderSelector<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Statement<'s, A = Global>
where
    A: Allocator,
{
    AtRule(AtRule<'s, A>),
    Declaration(Declaration<'s, A>),
    KeyframeBlock(KeyframeBlock<'s, A>),
    LessConditionalQualifiedRule(LessConditionalQualifiedRule<'s, A>),
    LessExtendRule(LessExtendRule<'s, A>),
    LessFunctionCall(Function<'s, A>),
    LessMixinCall(LessMixinCall<'s, A>),
    LessMixinDefinition(LessMixinDefinition<'s, A>),
    LessVariableCall(LessVariableCall<'s>),
    LessVariableDeclaration(LessVariableDeclaration<'s, A>),
    QualifiedRule(QualifiedRule<'s, A>),
    SassIfAtRule(SassIfAtRule<'s, A>),
    SassVariableDeclaration(SassVariableDeclaration<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    UnknownSassAtRule(Box<UnknownSassAtRule<'s, A>, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Str<'s> {
    pub value: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<StyleConditionKind<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum StyleConditionKind<'s, A = Global>
where
    A: Allocator,
{
    StyleInParens(StyleInParens<'s, A>),
    And(StyleConditionAnd<'s, A>),
    Or(StyleConditionOr<'s, A>),
    Not(StyleConditionNot<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleConditionAnd<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub style_in_parens: StyleInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleConditionNot<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub style_in_parens: StyleInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleConditionOr<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub style_in_parens: StyleInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleInParens<'s, A = Global>
where
    A: Allocator,
{
    pub kind: StyleInParensKind<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum StyleInParensKind<'s, A = Global>
where
    A: Allocator,
{
    Condition(StyleCondition<'s, A>),
    Feature(Declaration<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum StyleQuery<'s, A = Global>
where
    A: Allocator,
{
    Condition(StyleCondition<'s, A>),
    Feature(Declaration<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Stylesheet<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub statements: Vec<Statement<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsAnd<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub condition: SupportsInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsCondition<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<SupportsConditionKind<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SupportsConditionKind<'s, A = Global>
where
    A: Allocator,
{
    Not(SupportsNot<'s, A>),
    And(SupportsAnd<'s, A>),
    Or(SupportsOr<'s, A>),
    SupportsInParens(SupportsInParens<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsDecl<'s, A = Global>
where
    A: Allocator,
{
    pub decl: Declaration<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsInParens<'s, A = Global>
where
    A: Allocator,
{
    pub kind: SupportsInParensKind<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SupportsInParensKind<'s, A = Global>
where
    A: Allocator,
{
    SupportsCondition(SupportsCondition<'s, A>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Feature(Box<SupportsDecl<'s, A>, A>),
    Selector(SelectorList<'s, A>),
    Function(Function<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsNot<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub condition: SupportsInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsOr<'s, A = Global>
where
    A: Allocator,
{
    pub keyword: Ident<'s>,
    pub condition: SupportsInParens<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Syntax<'s, A = Global>
where
    A: Allocator,
{
    Wildcard(TokenWithSpan<'s>),
    Components(SyntaxComponents<'s, A>),
    String(InterpolableStr<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SyntaxComponent<'s> {
    Single(SyntaxMultiComponent<'s>),
    TransformList(SyntaxType<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SyntaxComponents<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub components: Vec<SyntaxComponent<'s>, A>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub combinator_spans: Vec<Span, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SyntaxMultiComponent<'s> {
    pub component: SyntaxSingleComponent<'s>,
    pub multiplier: Option<SyntaxMultiplierKind>,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub enum SyntaxMultiplierKind {
    /// `#`
    CommaSeperated,
    /// `+`
    SpaceSeperated,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SyntaxSingleComponent<'s> {
    Type(SyntaxType<'s>),
    Ident(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SyntaxType<'s> {
    pub name: Ident<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct TagNameSelector<'s, A = Global>
where
    A: Allocator,
{
    pub name: WqName<'s, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct TokenSeq<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub tokens: Vec<TokenWithSpan<'s>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum TypeSelector<'s, A = Global>
where
    A: Allocator,
{
    TagName(TagNameSelector<'s, A>),
    Universal(UniversalSelector<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UnicodeRange<'s> {
    pub prefix: char,
    pub start: u32,
    pub start_raw: &'s str,
    pub end: u32,
    pub end_raw: Option<&'s str>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UniversalSelector<'s, A = Global>
where
    A: Allocator,
{
    pub prefix: Option<NsPrefix<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum UnknownAtRulePrelude<'s, A = Global>
where
    A: Allocator,
{
    ComponentValue(ComponentValue<'s, A>),
    TokenSeq(TokenSeq<'s, A>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UnknownSassAtRule<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub prelude: Option<UnknownAtRulePrelude<'s, A>>,
    pub block: Option<SimpleBlock<'s, A>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UnquotedFontFamilyName<'s, A = Global>
where
    A: Allocator,
{
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub idents: Vec<InterpolableIdent<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Url<'s, A = Global>
where
    A: Allocator,
{
    pub name: Ident<'s>,
    pub value: Option<UrlValue<'s, A>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub modifiers: Vec<UrlModifier<'s, A>, A>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum UrlModifier<'s, A = Global>
where
    A: Allocator,
{
    Ident(InterpolableIdent<'s, A>),
    Function(Function<'s, A>),
}

/// `)` is excluded
#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UrlRaw<'s> {
    pub value: Cow<'s, str>,
    pub raw: &'s str,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum UrlValue<'s, A = Global>
where
    A: Allocator,
{
    Raw(UrlRaw<'s>),
    SassInterpolated(SassInterpolatedUrl<'s, A>),
    Str(InterpolableStr<'s, A>),
    LessEscapedStr(LessEscapedStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "serialize", serde(bound = ""))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct WqName<'s, A = Global>
where
    A: Allocator,
{
    pub name: InterpolableIdent<'s, A>,
    pub prefix: Option<NsPrefix<'s, A>>,
    pub span: Span,
}
