use raffia::{Parser, Syntax, ast::Stylesheet};

fn main() {
    let mut parser = Parser::new(
        "
a {
    /* comment */
    color: green;
}
    ",
        Syntax::Css,
    );
    let _ = parser.parse::<Stylesheet>().unwrap();
    println!("{:#?}", parser.comments());
}
