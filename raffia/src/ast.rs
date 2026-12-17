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
use std::borrow::Cow;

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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Apply<'s> {
    Ident(Ident<'s>),
    Function(Function<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AtRule<'s> {
    pub name: Ident<'s>,
    pub prelude: Option<AtRulePrelude<'s>>,
    pub block: Option<SimpleBlock<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum AtRulePrelude<'s> {
    Apply(Apply<'s>),
    Charset(Str<'s>),
    ColorProfile(ColorProfilePrelude<'s>),
    Container(ContainerPrelude<'s>),
    CounterStyle(InterpolableIdent<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    CustomMedia(Box<CustomMedia<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    CustomSelector(Box<CustomSelectorPrelude<'s>>),
    Document(DocumentPrelude<'s>),
    FontFeatureValues(FontFamilyName<'s>),
    FontPaletteValues(InterpolableIdent<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Function(Box<FunctionSignature<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Import(Box<ImportPrelude<'s>>),
    Keyframes(KeyframesName<'s>),
    Layer(LayerNames<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessImport(Box<LessImportPrelude<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessPlugin(Box<LessPlugin<'s>>),
    Media(MediaQueryList<'s>),
    Mixin(Mixin<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Namespace(Box<NamespacePrelude<'s>>),
    Nest(SelectorList<'s>),
    Page(PageSelectorList<'s>),
    PositionTry(InterpolableIdent<'s>),
    Property(InterpolableIdent<'s>),
    SassAtRoot(SassAtRoot<'s>),
    SassContent(SassContent<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassEach(Box<SassEach<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassExpr(Box<ComponentValue<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassExtend(Box<SassExtend<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassFor(Box<SassFor<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassForward(Box<SassForward<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassFunction(Box<SassFunction<'s>>),
    SassImport(SassImportPrelude<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassInclude(Box<SassInclude<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassMixin(Box<SassMixin<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassUse(Box<SassUse<'s>>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Scope(Box<ScopePrelude<'s>>),
    ScrollTimeline(InterpolableIdent<'s>),
    Supports(SupportsCondition<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Unknown(Box<UnknownAtRulePrelude<'s>>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AttributeSelector<'s> {
    pub name: WqName<'s>,
    pub matcher: Option<AttributeSelectorMatcher>,
    pub value: Option<AttributeSelectorValue<'s>>,
    pub modifier: Option<AttributeSelectorModifier<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct AttributeSelectorModifier<'s> {
    pub ident: InterpolableIdent<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum AttributeSelectorValue<'s> {
    Ident(InterpolableIdent<'s>),
    Str(InterpolableStr<'s>),
    Percentage(Percentage<'s>),
    LessEscapedStr(LessEscapedStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct BracketBlock<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub value: Vec<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Calc<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<ComponentValue<'s>>,
    pub op: CalcOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<ComponentValue<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ClassSelector<'s> {
    pub name: InterpolableIdent<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ColorProfilePrelude<'s> {
    DashedIdent(InterpolableIdent<'s>),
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
pub struct ComplexSelector<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub children: Vec<ComplexSelectorChild<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ComplexSelectorChild<'s> {
    CompoundSelector(CompoundSelector<'s>),
    Combinator(Combinator),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ComponentValue<'s> {
    BracketBlock(BracketBlock<'s>),
    Calc(Calc<'s>),
    Delimiter(Delimiter),
    Dimension(Dimension<'s>),
    Function(Function<'s>),
    HexColor(HexColor<'s>),
    IdSelector(IdSelector<'s>),
    ImportantAnnotation(ImportantAnnotation<'s>),
    InterpolableIdent(InterpolableIdent<'s>),
    InterpolableStr(InterpolableStr<'s>),
    LayerName(LayerName<'s>),
    LessBinaryOperation(LessBinaryOperation<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessCondition(Box<LessCondition<'s>>),
    LessDetachedRuleset(LessDetachedRuleset<'s>),
    LessEscapedStr(LessEscapedStr<'s>),
    LessJavaScriptSnippet(LessJavaScriptSnippet<'s>),
    LessList(LessList<'s>),
    LessMixinCall(LessMixinCall<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessNamespaceValue(Box<LessNamespaceValue<'s>>),
    LessNegativeValue(LessNegativeValue<'s>),
    LessParenthesizedOperation(LessParenthesizedOperation<'s>),
    LessPercentKeyword(LessPercentKeyword),
    LessPropertyVariable(LessPropertyVariable<'s>),
    LessVariable(LessVariable<'s>),
    LessVariableVariable(LessVariableVariable<'s>),
    Number(Number<'s>),
    Percentage(Percentage<'s>),
    Ratio(Ratio<'s>),
    SassArbitraryArgument(SassArbitraryArgument<'s>),
    SassBinaryExpression(SassBinaryExpression<'s>),
    SassKeywordArgument(SassKeywordArgument<'s>),
    SassList(SassList<'s>),
    SassMap(SassMap<'s>),
    SassQualifiedName(SassQualifiedName<'s>),
    SassNestingDeclaration(SassNestingDeclaration<'s>),
    SassParenthesizedExpression(SassParenthesizedExpression<'s>),
    SassParentSelector(NestingSelector<'s>),
    SassUnaryExpression(SassUnaryExpression<'s>),
    SassVariable(SassVariable<'s>),
    Syntax(Syntax<'s>),
    TokenWithSpan(TokenWithSpan<'s>),
    UnicodeRange(UnicodeRange<'s>),
    Url(Url<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ComponentValues<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub values: Vec<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CompoundSelector<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub children: Vec<SimpleSelector<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CompoundSelectorList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<CompoundSelector<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<ContainerConditionKind<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ContainerConditionKind<'s> {
    QueryInParens(QueryInParens<'s>),
    And(ContainerConditionAnd<'s>),
    Or(ContainerConditionOr<'s>),
    Not(ContainerConditionNot<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerConditionAnd<'s> {
    pub keyword: Ident<'s>,
    pub query_in_parens: QueryInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerConditionNot<'s> {
    pub keyword: Ident<'s>,
    pub query_in_parens: QueryInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerConditionOr<'s> {
    pub keyword: Ident<'s>,
    pub query_in_parens: QueryInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ContainerPrelude<'s> {
    pub name: Option<InterpolableIdent<'s>>,
    pub condition: ContainerCondition<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum CssType<'s> {
    SyntaxComponent(SyntaxComponent<'s>),
    Type(Function<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomMedia<'s> {
    pub name: InterpolableIdent<'s>,
    pub value: CustomMediaValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum CustomMediaValue<'s> {
    MediaQueryList(MediaQueryList<'s>),
    True(Ident<'s>),
    False(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomSelector<'s> {
    pub prefix_arg: Option<CustomSelectorArg<'s>>,
    pub name: Ident<'s>,
    pub args: Option<CustomSelectorArgs<'s>>,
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
pub struct CustomSelectorArgs<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<CustomSelectorArg<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct CustomSelectorPrelude<'s> {
    pub custom_selector: CustomSelector<'s>,
    pub selector: SelectorList<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Declaration<'s> {
    pub name: InterpolableIdent<'s>,
    pub name_prefix: Option<char>,
    pub name_suffix: Option<char>,
    pub colon_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub value: Vec<ComponentValue<'s>>,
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
pub struct DocumentPrelude<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub matchers: Vec<DocumentPreludeMatcher<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum DocumentPreludeMatcher<'s> {
    Url(Url<'s>),
    Function(Function<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum FontFamilyName<'s> {
    Str(InterpolableStr<'s>),
    Unquoted(UnquotedFontFamilyName<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Function<'s> {
    pub name: FunctionName<'s>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum FunctionName<'s> {
    Ident(InterpolableIdent<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SassQualifiedName(Box<SassQualifiedName<'s>>),
    LessListFunction(LessListFunction),
    LessFormatFunction(LessFormatFunction),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionParam<'s> {
    pub name: Ident<'s>,
    pub ty: Option<CssType<'s>>,
    pub default_value: Option<FunctionParamDefaultValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionParamDefaultValue<'s> {
    pub colon_span: Span,
    pub value: Option<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionReturnType<'s> {
    pub ty: CssType<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct FunctionSignature<'s> {
    pub name: Ident<'s>,
    pub open_paren_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub params: Vec<FunctionParam<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub param_comma_spans: Vec<Span>,
    pub close_paren_span: Span,
    pub returns: Option<FunctionReturnType<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ImportPrelude<'s> {
    pub href: ImportPreludeHref<'s>,
    pub layer: Option<ImportPreludeLayer<'s>>,
    pub supports: Option<ImportPreludeSupports<'s>>,
    pub media: Option<MediaQueryList<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ImportPreludeHref<'s> {
    Str(InterpolableStr<'s>),
    Url(Url<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ImportPreludeLayer<'s> {
    Empty(Ident<'s>),
    WithName(Function<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ImportPreludeSupports<'s> {
    pub kind: ImportPreludeSupportsKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ImportPreludeSupportsKind<'s> {
    SupportsCondition(SupportsCondition<'s>),
    Declaration(Declaration<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum InterpolableIdent<'s> {
    Literal(Ident<'s>),
    SassInterpolated(SassInterpolatedIdent<'s>),
    LessInterpolated(LessInterpolatedIdent<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum InterpolableStr<'s> {
    Literal(Str<'s>),
    SassInterpolated(SassInterpolatedStr<'s>),
    LessInterpolated(LessInterpolatedStr<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct IdSelector<'s> {
    pub name: InterpolableIdent<'s>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct KeyframeBlock<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<KeyframeSelector<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub block: SimpleBlock<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum KeyframeSelector<'s> {
    Ident(InterpolableIdent<'s>),
    Percentage(Percentage<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum KeyframesName<'s> {
    Ident(InterpolableIdent<'s>),
    Str(InterpolableStr<'s>),
    LessVariable(LessVariable<'s>),
    LessEscapedStr(LessEscapedStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LanguageRange<'s> {
    Str(InterpolableStr<'s>),
    Ident(InterpolableIdent<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LanguageRangeList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub ranges: Vec<LanguageRange<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LayerName<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub idents: Vec<InterpolableIdent<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LayerNames<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub names: Vec<LayerName<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessBinaryCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<LessCondition<'s>>,
    pub op: LessBinaryConditionOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<LessCondition<'s>>,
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
pub struct LessBinaryOperation<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<ComponentValue<'s>>,
    pub op: LessOperationOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessCondition<'s> {
    Binary(LessBinaryCondition<'s>),
    Negated(LessNegatedCondition<'s>),
    Parenthesized(LessParenthesizedCondition<'s>),
    Value(ComponentValue<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessConditionalQualifiedRule<'s> {
    pub selector: SelectorList<'s>,
    pub guard: LessConditions<'s>,
    pub block: SimpleBlock<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessConditions<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<LessCondition<'s>>,
    pub when_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessDetachedRuleset<'s> {
    pub block: SimpleBlock<'s>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessExtend<'s> {
    pub selector: ComplexSelector<'s>,
    pub all: Option<Ident<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessExtendList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<LessExtend<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessExtendRule<'s> {
    pub nesting_selector: NestingSelector<'s>,
    pub name_of_extend: Ident<'s>,
    pub extend: LessExtendList<'s>,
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
pub struct LessImportOptions<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub names: Vec<Ident<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessImportPrelude<'s> {
    pub href: ImportPreludeHref<'s>,
    pub options: LessImportOptions<'s>,
    pub media: Option<MediaQueryList<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessInterpolatedIdent<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<LessInterpolatedIdentElement<'s>>,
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
pub struct LessInterpolatedStr<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<LessInterpolatedStrElement<'s>>,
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
pub struct LessList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<ComponentValue<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_opt_vec"))]
    pub comma_spans: Option<Vec<Span>>,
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
pub struct LessLookups<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub lookups: Vec<LessLookup<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinArgument<'s> {
    Named(LessMixinNamedArgument<'s>),
    Value(ComponentValue<'s>),
    Variadic(LessMixinVariadicArgument<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinArguments<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<LessMixinArgument<'s>>,
    pub is_comma_separated: bool,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub separator_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinCall<'s> {
    pub callee: LessMixinCallee<'s>,
    pub args: Option<LessMixinArguments<'s>>,
    pub important: Option<ImportantAnnotation<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinCallee<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub children: Vec<LessMixinCalleeChild<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinCalleeChild<'s> {
    pub name: LessMixinName<'s>,
    pub combinator: Option<Combinator>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinDefinition<'s> {
    pub name: LessMixinName<'s>,
    pub params: LessMixinParameters<'s>,
    pub guard: Option<LessConditions<'s>>,
    pub block: SimpleBlock<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinName<'s> {
    ClassSelector(ClassSelector<'s>),
    IdSelector(IdSelector<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinNamedArgument<'s> {
    pub name: LessMixinParameterName<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinNamedParameter<'s> {
    pub name: LessMixinParameterName<'s>,
    pub value: Option<LessMixinNamedParameterDefaultValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinNamedParameterDefaultValue<'s> {
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessMixinParameter<'s> {
    Named(LessMixinNamedParameter<'s>),
    Unnamed(LessMixinUnnamedParameter<'s>),
    Variadic(LessMixinVariadicParameter<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinParameters<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub params: Vec<LessMixinParameter<'s>>,
    pub is_comma_separated: bool,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub separator_spans: Vec<Span>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessMixinUnnamedParameter<'s> {
    pub value: ComponentValue<'s>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessNamespaceValue<'s> {
    pub callee: LessNamespaceValueCallee<'s>,
    pub lookups: LessLookups<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessNamespaceValueCallee<'s> {
    LessMixinCall(LessMixinCall<'s>),
    LessVariable(LessVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessNegatedCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub condition: Box<LessCondition<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessNegativeValue<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub value: Box<ComponentValue<'s>>,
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
pub struct LessParenthesizedCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub condition: Box<LessCondition<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessParenthesizedOperation<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub operation: Box<ComponentValue<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessPlugin<'s> {
    pub path: LessPluginPath<'s>,
    pub args: Option<TokenSeq<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum LessPluginPath<'s> {
    Str(Str<'s>),
    Url(Url<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct LessVariableDeclaration<'s> {
    pub name: LessVariable<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaAnd<'s> {
    pub keyword: Ident<'s>,
    pub media_in_parens: MediaInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<MediaConditionKind<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaConditionAfterMediaType<'s> {
    pub and: Ident<'s>,
    pub condition: MediaCondition<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaConditionKind<'s> {
    MediaInParens(MediaInParens<'s>),
    And(MediaAnd<'s>),
    Or(MediaOr<'s>),
    Not(MediaNot<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaFeature<'s> {
    Plain(MediaFeaturePlain<'s>),
    Boolean(MediaFeatureBoolean<'s>),
    Range(MediaFeatureRange<'s>),
    RangeInterval(MediaFeatureRangeInterval<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaFeatureName<'s> {
    Ident(InterpolableIdent<'s>),
    SassVariable(SassVariable<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureBoolean<'s> {
    pub name: MediaFeatureName<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeaturePlain<'s> {
    pub name: MediaFeatureName<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureRange<'s> {
    pub left: ComponentValue<'s>,
    pub comparison: MediaFeatureComparison,
    pub right: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaFeatureRangeInterval<'s> {
    pub left: ComponentValue<'s>,
    pub left_comparison: MediaFeatureComparison,
    pub name: MediaFeatureName<'s>,
    pub right_comparison: MediaFeatureComparison,
    pub right: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaInParens<'s> {
    pub kind: MediaInParensKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaInParensKind<'s> {
    MediaCondition(MediaCondition<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    MediaFeature(Box<MediaFeature<'s>>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaNot<'s> {
    pub keyword: Ident<'s>,
    pub media_in_parens: MediaInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaOr<'s> {
    pub keyword: Ident<'s>,
    pub media_in_parens: MediaInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum MediaQuery<'s> {
    ConditionOnly(MediaCondition<'s>),
    WithType(MediaQueryWithType<'s>),
    Function(Function<'s>),
    LessVariable(LessVariable<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    LessNamespaceValue(Box<LessNamespaceValue<'s>>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaQueryList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub queries: Vec<MediaQuery<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct MediaQueryWithType<'s> {
    pub modifier: Option<Ident<'s>>,
    pub media_type: InterpolableIdent<'s>,
    pub condition: Option<MediaConditionAfterMediaType<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Mixin<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    FunctionSignature(Box<FunctionSignature<'s>>),
    Ident(Ident<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NamespacePrelude<'s> {
    pub prefix: Option<InterpolableIdent<'s>>,
    pub uri: NamespacePreludeUri<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum NamespacePreludeUri<'s> {
    Str(InterpolableStr<'s>),
    Url(Url<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NestingSelector<'s> {
    pub suffix: Option<InterpolableIdent<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NsPrefix<'s> {
    pub kind: Option<NsPrefixKind<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum NsPrefixKind<'s> {
    Ident(InterpolableIdent<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Nth<'s> {
    pub index: NthIndex<'s>,
    pub matcher: Option<NthMatcher<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct NthMatcher<'s> {
    pub selector: Option<SelectorList<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PageSelector<'s> {
    pub name: Option<InterpolableIdent<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub pseudo: Vec<PseudoPage<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PageSelectorList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<PageSelector<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoClassSelector<'s> {
    pub name: InterpolableIdent<'s>,
    pub arg: Option<PseudoClassSelectorArg<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoClassSelectorArg<'s> {
    pub kind: PseudoClassSelectorArgKind<'s>,
    pub l_paren: Span,
    pub r_paren: Span,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum PseudoClassSelectorArgKind<'s> {
    CompoundSelector(CompoundSelector<'s>),
    CompoundSelectorList(CompoundSelectorList<'s>),
    Ident(InterpolableIdent<'s>),
    LanguageRangeList(LanguageRangeList<'s>),
    Nth(Nth<'s>),
    Number(Number<'s>),
    RelativeSelectorList(RelativeSelectorList<'s>),
    SelectorList(SelectorList<'s>),
    LessExtendList(LessExtendList<'s>),
    TokenSeq(TokenSeq<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoElementSelector<'s> {
    pub name: InterpolableIdent<'s>,
    pub arg: Option<PseudoElementSelectorArg<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoElementSelectorArg<'s> {
    pub kind: PseudoElementSelectorArgKind<'s>,
    pub l_paren: Span,
    pub r_paren: Span,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum PseudoElementSelectorArgKind<'s> {
    CompoundSelector(CompoundSelector<'s>),
    Ident(InterpolableIdent<'s>),
    TokenSeq(TokenSeq<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct PseudoPage<'s> {
    pub name: InterpolableIdent<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct QualifiedRule<'s> {
    pub selector: SelectorList<'s>,
    pub block: SimpleBlock<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct QueryInParens<'s> {
    pub kind: QueryInParensKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum QueryInParensKind<'s> {
    ContainerCondition(ContainerCondition<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    SizeFeature(Box<MediaFeature<'s>>),
    StyleQuery(StyleQuery<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    ScrollState(Box<MediaFeature<'s>>),
    Anchored(StyleQuery<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct RelativeSelector<'s> {
    pub combinator: Option<Combinator>,
    pub complex_selector: ComplexSelector<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct RelativeSelectorList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<RelativeSelector<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassArbitraryArgument<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub value: Box<ComponentValue<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassAtRoot<'s> {
    pub kind: SassAtRootKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassAtRootKind<'s> {
    Selector(SelectorList<'s>),
    Query(SassAtRootQuery<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassAtRootQuery<'s> {
    pub modifier: SassAtRootQueryModifier,
    pub colon_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    /// space-separated rule names
    pub rules: Vec<SassAtRootQueryRule<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassAtRootQueryRule<'s> {
    Ident(InterpolableIdent<'s>),
    Str(InterpolableStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassBinaryExpression<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub left: Box<ComponentValue<'s>>,
    pub op: SassBinaryOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub right: Box<ComponentValue<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassConditionalClause<'s> {
    pub condition: ComponentValue<'s>,
    pub block: SimpleBlock<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassContent<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<ComponentValue<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassEach<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub bindings: Vec<SassVariable<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub in_span: Span,
    pub expr: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassExtend<'s> {
    pub selectors: CompoundSelectorList<'s>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassFor<'s> {
    pub binding: SassVariable<'s>,
    pub from_span: Span,
    pub start: ComponentValue<'s>,
    pub end: ComponentValue<'s>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassForward<'s> {
    pub path: InterpolableStr<'s>,
    pub prefix: Option<SassForwardPrefix<'s>>,
    pub visibility: Option<SassForwardVisibility<'s>>,
    pub config: Option<SassModuleConfig<'s>>,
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
pub struct SassForwardVisibility<'s> {
    pub modifier: SassForwardVisibilityModifier,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub members: Vec<SassForwardMember<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassFunction<'s> {
    pub name: Ident<'s>,
    pub parameters: SassParameters<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassIfAtRule<'s> {
    pub if_clause: SassConditionalClause<'s>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub else_if_clauses: Vec<SassConditionalClause<'s>>,
    pub else_clause: Option<SimpleBlock<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub else_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassImportPrelude<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub paths: Vec<Str<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInclude<'s> {
    pub name: FunctionName<'s>,
    pub arguments: Option<SassIncludeArgs<'s>>,
    pub content_block_params: Option<SassIncludeContentBlockParams<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassIncludeArgs<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub args: Vec<ComponentValue<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassIncludeContentBlockParams<'s> {
    pub using_span: Span,
    pub params: SassParameters<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInterpolatedIdent<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<SassInterpolatedIdentElement<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassInterpolatedIdentElement<'s> {
    Expression(ComponentValue<'s>),
    Static(InterpolableIdentStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInterpolatedStr<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<SassInterpolatedStrElement<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassInterpolatedStrElement<'s> {
    Expression(ComponentValue<'s>),
    Static(InterpolableStrStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassInterpolatedUrl<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<SassInterpolatedUrlElement<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SassInterpolatedUrlElement<'s> {
    Expression(ComponentValue<'s>),
    Static(InterpolableUrlStaticPart<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassKeywordArgument<'s> {
    pub name: SassVariable<'s>,
    pub colon_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub value: Box<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub elements: Vec<ComponentValue<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_opt_vec"))]
    pub comma_spans: Option<Vec<Span>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassMap<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub items: Vec<SassMapItem<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassMapItem<'s> {
    pub key: ComponentValue<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassMixin<'s> {
    pub name: Ident<'s>,
    pub parameters: Option<SassParameters<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassModuleConfig<'s> {
    pub with_span: Span,
    pub lparen_span: Span,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub items: Vec<SassModuleConfigItem<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassModuleConfigItem<'s> {
    pub variable: SassVariable<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub flags: Vec<SassFlag<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassNestingDeclaration<'s> {
    pub block: SimpleBlock<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParameter<'s> {
    pub name: SassVariable<'s>,
    pub default_value: Option<SassParameterDefaultValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParameterDefaultValue<'s> {
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParameters<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub params: Vec<SassParameter<'s>>,
    pub arbitrary_param: Option<SassArbitraryParameter<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassParenthesizedExpression<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub expr: Box<ComponentValue<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassPlaceholderSelector<'s> {
    pub name: InterpolableIdent<'s>,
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
pub struct SassUnaryExpression<'s> {
    pub op: SassUnaryOperator,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    pub expr: Box<ComponentValue<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassUse<'s> {
    pub path: InterpolableStr<'s>,
    pub namespace: Option<SassUseNamespace<'s>>,
    pub config: Option<SassModuleConfig<'s>>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SassVariableDeclaration<'s> {
    pub namespace: Option<Ident<'s>>,
    pub name: SassVariable<'s>,
    pub colon_span: Span,
    pub value: ComponentValue<'s>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub flags: Vec<SassFlag<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ScopeEnd<'s> {
    pub to_span: Span,
    pub lparen_span: Span,
    pub selector: SelectorList<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum ScopePrelude<'s> {
    StartOnly(ScopeStart<'s>),
    EndOnly(ScopeEnd<'s>),
    Both(ScopeStartWithEnd<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ScopeStart<'s> {
    pub selector: SelectorList<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct ScopeStartWithEnd<'s> {
    pub start: ScopeStart<'s>,
    pub end: ScopeEnd<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SelectorList<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub selectors: Vec<ComplexSelector<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub comma_spans: Vec<Span>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SimpleBlock<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub statements: Vec<Statement<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SimpleSelector<'s> {
    Class(ClassSelector<'s>),
    Id(IdSelector<'s>),
    Type(TypeSelector<'s>),
    Attribute(AttributeSelector<'s>),
    PseudoClass(PseudoClassSelector<'s>),
    PseudoElement(PseudoElementSelector<'s>),
    Nesting(NestingSelector<'s>),
    SassPlaceholder(SassPlaceholderSelector<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Statement<'s> {
    AtRule(AtRule<'s>),
    Declaration(Declaration<'s>),
    KeyframeBlock(KeyframeBlock<'s>),
    LessConditionalQualifiedRule(LessConditionalQualifiedRule<'s>),
    LessExtendRule(LessExtendRule<'s>),
    LessFunctionCall(Function<'s>),
    LessMixinCall(LessMixinCall<'s>),
    LessMixinDefinition(LessMixinDefinition<'s>),
    LessVariableCall(LessVariableCall<'s>),
    LessVariableDeclaration(LessVariableDeclaration<'s>),
    QualifiedRule(QualifiedRule<'s>),
    SassIfAtRule(SassIfAtRule<'s>),
    SassVariableDeclaration(SassVariableDeclaration<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    UnknownSassAtRule(Box<UnknownSassAtRule<'s>>),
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
pub struct StyleCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<StyleConditionKind<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum StyleConditionKind<'s> {
    StyleInParens(StyleInParens<'s>),
    And(StyleConditionAnd<'s>),
    Or(StyleConditionOr<'s>),
    Not(StyleConditionNot<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleConditionAnd<'s> {
    pub keyword: Ident<'s>,
    pub style_in_parens: StyleInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleConditionNot<'s> {
    pub keyword: Ident<'s>,
    pub style_in_parens: StyleInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleConditionOr<'s> {
    pub keyword: Ident<'s>,
    pub style_in_parens: StyleInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct StyleInParens<'s> {
    pub kind: StyleInParensKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum StyleInParensKind<'s> {
    Condition(StyleCondition<'s>),
    Feature(Declaration<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum StyleQuery<'s> {
    Condition(StyleCondition<'s>),
    Feature(Declaration<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Stylesheet<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub statements: Vec<Statement<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsAnd<'s> {
    pub keyword: Ident<'s>,
    pub condition: SupportsInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsCondition<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub conditions: Vec<SupportsConditionKind<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SupportsConditionKind<'s> {
    Not(SupportsNot<'s>),
    And(SupportsAnd<'s>),
    Or(SupportsOr<'s>),
    SupportsInParens(SupportsInParens<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsDecl<'s> {
    pub decl: Declaration<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsInParens<'s> {
    pub kind: SupportsInParensKind<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum SupportsInParensKind<'s> {
    SupportsCondition(SupportsCondition<'s>),
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_box"))]
    Feature(Box<SupportsDecl<'s>>),
    Selector(SelectorList<'s>),
    Function(Function<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsNot<'s> {
    pub keyword: Ident<'s>,
    pub condition: SupportsInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct SupportsOr<'s> {
    pub keyword: Ident<'s>,
    pub condition: SupportsInParens<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum Syntax<'s> {
    Wildcard(TokenWithSpan<'s>),
    Components(SyntaxComponents<'s>),
    String(InterpolableStr<'s>),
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
pub struct SyntaxComponents<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub components: Vec<SyntaxComponent<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub combinator_spans: Vec<Span>,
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct TagNameSelector<'s> {
    pub name: WqName<'s>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct TokenSeq<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub tokens: Vec<TokenWithSpan<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum TypeSelector<'s> {
    TagName(TagNameSelector<'s>),
    Universal(UniversalSelector<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UniversalSelector<'s> {
    pub prefix: Option<NsPrefix<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum UnknownAtRulePrelude<'s> {
    ComponentValue(ComponentValue<'s>),
    TokenSeq(TokenSeq<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UnknownSassAtRule<'s> {
    pub name: InterpolableIdent<'s>,
    pub prelude: Option<UnknownAtRulePrelude<'s>>,
    pub block: Option<SimpleBlock<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct UnquotedFontFamilyName<'s> {
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub idents: Vec<InterpolableIdent<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct Url<'s> {
    pub name: Ident<'s>,
    pub value: Option<UrlValue<'s>>,
    #[cfg_attr(feature = "serialize", serde(serialize_with = "serialize_vec"))]
    pub modifiers: Vec<UrlModifier<'s>>,
    pub span: Span,
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(untagged))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum UrlModifier<'s> {
    Ident(InterpolableIdent<'s>),
    Function(Function<'s>),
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
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
#[cfg_attr(feature = "variant_helpers", derive(EnumAsIs))]
pub enum UrlValue<'s> {
    Raw(UrlRaw<'s>),
    SassInterpolated(SassInterpolatedUrl<'s>),
    Str(InterpolableStr<'s>),
    LessEscapedStr(LessEscapedStr<'s>),
}

#[derive(Clone, Debug, Spanned, PartialEq)]
#[cfg_attr(feature = "serialize", derive(Serialize))]
#[cfg_attr(feature = "serialize", serde(tag = "type", rename_all = "camelCase"))]
#[cfg_attr(feature = "span_ignored_eq", derive(SpanIgnoredEq))]
pub struct WqName<'s> {
    pub name: InterpolableIdent<'s>,
    pub prefix: Option<NsPrefix<'s>>,
    pub span: Span,
}
