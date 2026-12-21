use super::token::*;

pub(crate) trait TokenSymbol {
    const SYMBOL_TEXT: &'static str;
}

impl TokenSymbol for Eof {
    const SYMBOL_TEXT: &'static str = "<eof>";
}

impl TokenSymbol for Ampersand {
    const SYMBOL_TEXT: &'static str = "&";
}

impl TokenSymbol for Asterisk {
    const SYMBOL_TEXT: &'static str = "*";
}

impl TokenSymbol for AsteriskEqual {
    const SYMBOL_TEXT: &'static str = "*=";
}

impl TokenSymbol for At {
    const SYMBOL_TEXT: &'static str = "@";
}

impl TokenSymbol for AtKeyword<'_> {
    const SYMBOL_TEXT: &'static str = "<at-keyword>";
}

impl TokenSymbol for AtLBraceVar<'_> {
    const SYMBOL_TEXT: &'static str = "@{";
}

impl TokenSymbol for BacktickCode<'_> {
    const SYMBOL_TEXT: &'static str = "<backtick code>";
}

impl TokenSymbol for Bar {
    const SYMBOL_TEXT: &'static str = "|";
}

impl TokenSymbol for BarBar {
    const SYMBOL_TEXT: &'static str = "||";
}

impl TokenSymbol for BarEqual {
    const SYMBOL_TEXT: &'static str = "|=";
}

impl TokenSymbol for CaretEqual {
    const SYMBOL_TEXT: &'static str = "^=";
}

impl TokenSymbol for Cdc {
    const SYMBOL_TEXT: &'static str = "<CDC>";
}

impl TokenSymbol for Cdo {
    const SYMBOL_TEXT: &'static str = "<CDO>";
}

impl TokenSymbol for Colon {
    const SYMBOL_TEXT: &'static str = ":";
}

impl TokenSymbol for ColonColon {
    const SYMBOL_TEXT: &'static str = "::";
}

impl TokenSymbol for Comma {
    const SYMBOL_TEXT: &'static str = ",";
}

impl TokenSymbol for Dedent {
    const SYMBOL_TEXT: &'static str = "<dedent>";
}

impl TokenSymbol for Dimension<'_> {
    const SYMBOL_TEXT: &'static str = "<dimension>";
}

impl TokenSymbol for DollarEqual {
    const SYMBOL_TEXT: &'static str = "$=";
}

impl TokenSymbol for DollarLBraceVar<'_> {
    const SYMBOL_TEXT: &'static str = "${";
}

impl TokenSymbol for DollarVar<'_> {
    const SYMBOL_TEXT: &'static str = "$var";
}

impl TokenSymbol for Dot {
    const SYMBOL_TEXT: &'static str = ".";
}

impl TokenSymbol for DotDotDot {
    const SYMBOL_TEXT: &'static str = "...";
}

impl TokenSymbol for Equal {
    const SYMBOL_TEXT: &'static str = "=";
}

impl TokenSymbol for EqualEqual {
    const SYMBOL_TEXT: &'static str = "==";
}

impl TokenSymbol for Exclamation {
    const SYMBOL_TEXT: &'static str = "!";
}

impl TokenSymbol for ExclamationEqual {
    const SYMBOL_TEXT: &'static str = "!=";
}

impl TokenSymbol for GreaterThan {
    const SYMBOL_TEXT: &'static str = ">";
}

impl TokenSymbol for GreaterThanEqual {
    const SYMBOL_TEXT: &'static str = ">=";
}

impl TokenSymbol for Hash<'_> {
    const SYMBOL_TEXT: &'static str = "<hash>";
}

impl TokenSymbol for HashLBrace {
    const SYMBOL_TEXT: &'static str = "#{";
}

impl TokenSymbol for Ident<'_> {
    const SYMBOL_TEXT: &'static str = "<ident>";
}

impl TokenSymbol for Indent {
    const SYMBOL_TEXT: &'static str = "<indent>";
}

impl TokenSymbol for LBrace {
    const SYMBOL_TEXT: &'static str = "{";
}

impl TokenSymbol for LBracket {
    const SYMBOL_TEXT: &'static str = "[";
}

impl TokenSymbol for LessThan {
    const SYMBOL_TEXT: &'static str = "<";
}

impl TokenSymbol for LessThanEqual {
    const SYMBOL_TEXT: &'static str = "<=";
}

impl TokenSymbol for Linebreak {
    const SYMBOL_TEXT: &'static str = "<linebreak>";
}

impl TokenSymbol for LParen {
    const SYMBOL_TEXT: &'static str = "(";
}

impl TokenSymbol for Minus {
    const SYMBOL_TEXT: &'static str = "-";
}

impl TokenSymbol for Number<'_> {
    const SYMBOL_TEXT: &'static str = "<number>";
}

impl TokenSymbol for NumberSign {
    const SYMBOL_TEXT: &'static str = "#";
}

impl TokenSymbol for Percent {
    const SYMBOL_TEXT: &'static str = "%";
}

impl TokenSymbol for Percentage<'_> {
    const SYMBOL_TEXT: &'static str = "<percentage>";
}

impl TokenSymbol for Plus {
    const SYMBOL_TEXT: &'static str = "+";
}

impl TokenSymbol for PlusUnderscore {
    const SYMBOL_TEXT: &'static str = "+_";
}

impl TokenSymbol for Question {
    const SYMBOL_TEXT: &'static str = "?";
}

impl TokenSymbol for RBrace {
    const SYMBOL_TEXT: &'static str = "}";
}

impl TokenSymbol for RBracket {
    const SYMBOL_TEXT: &'static str = "]";
}

impl TokenSymbol for RParen {
    const SYMBOL_TEXT: &'static str = ")";
}

impl TokenSymbol for Semicolon {
    const SYMBOL_TEXT: &'static str = ";";
}

impl TokenSymbol for Solidus {
    const SYMBOL_TEXT: &'static str = "/";
}

impl TokenSymbol for Str<'_> {
    const SYMBOL_TEXT: &'static str = "<string>";
}

impl TokenSymbol for StrTemplate<'_> {
    const SYMBOL_TEXT: &'static str = "<string template>";
}

impl TokenSymbol for Tilde {
    const SYMBOL_TEXT: &'static str = "~";
}

impl TokenSymbol for TildeEqual {
    const SYMBOL_TEXT: &'static str = "~=";
}

impl TokenSymbol for UrlRaw<'_> {
    const SYMBOL_TEXT: &'static str = "<url>";
}

impl TokenSymbol for UrlTemplate<'_> {
    const SYMBOL_TEXT: &'static str = "<url template>";
}

impl Token<'_> {
    #[inline]
    pub(crate) fn symbol(&self) -> &'static str {
        use Token::*;
        match self {
            Eof(..) => "<eof>",
            Ampersand(..) => "&",
            Asterisk(..) => "*",
            AsteriskEqual(..) => "*=",
            At(..) => "@",
            AtKeyword(..) => "<at-keyword>",
            AtLBraceVar(..) => "@{",
            BacktickCode(..) => "<backtick code>",
            Bar(..) => "|",
            BarBar(..) => "||",
            BarEqual(..) => "|=",
            CaretEqual(..) => "^=",
            Cdc(..) => "<CDC>",
            Cdo(..) => "<CDO>",
            Colon(..) => ":",
            ColonColon(..) => "::",
            Comma(..) => ",",
            Dedent(..) => "<dedent>",
            Dimension(..) => "<dimension>",
            DollarEqual(..) => "$=",
            DollarLBraceVar(..) => "${",
            DollarVar(..) => "$var",
            Dot(..) => ".",
            DotDotDot(..) => "...",
            Equal(..) => "=",
            EqualEqual(..) => "==",
            Exclamation(..) => "!",
            ExclamationEqual(..) => "!=",
            GreaterThan(..) => ">",
            GreaterThanEqual(..) => ">=",
            Hash(..) => "<hash>",
            HashLBrace(..) => "#{",
            Ident(..) => "<ident>",
            Indent(..) => "<indent>",
            LBrace(..) => "{",
            LBracket(..) => "[",
            LessThan(..) => "<",
            LessThanEqual(..) => "<=",
            Linebreak(..) => "<linebreak>",
            LParen(..) => "(",
            Minus(..) => "-",
            Number(..) => "<number>",
            NumberSign(..) => "#",
            Percent(..) => "%",
            Percentage(..) => "<percentage>",
            Plus(..) => "+",
            PlusUnderscore(..) => "+_",
            Question(..) => "?",
            RBrace(..) => "}",
            RBracket(..) => "]",
            RParen(..) => ")",
            Semicolon(..) => ";",
            Solidus(..) => "/",
            Str(..) => "<string>",
            StrTemplate(..) => "<string template>",
            Tilde(..) => "~",
            TildeEqual(..) => "~=",
            UrlRaw(..) => "<url>",
            UrlTemplate(..) => "<url template>",
            Unknown(..) => "<unknown token>",
        }
    }
}
