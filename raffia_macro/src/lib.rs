use proc_macro::TokenStream;
use quote::quote;
use syn::{Data, DeriveInput, Fields};

#[proc_macro_derive(Spanned)]
pub fn spanned_derive(input: TokenStream) -> TokenStream {
    let ast: DeriveInput = syn::parse(input).unwrap();
    let name = &ast.ident;
    let (impl_generics, ty_generics, where_clause) = ast.generics.split_for_impl();

    let generated = match &ast.data {
        Data::Struct(..) => quote! {
            impl #impl_generics crate::pos::Spanned for #name #ty_generics #where_clause {
                #[inline]
                fn span(&self) -> &Span {
                    &self.span
                }
            }
        },
        Data::Enum(data_enum) => {
            let variants = data_enum.variants.iter().map(|variant| {
                let ident = &variant.ident;
                let fields = &variant.fields;
                match fields {
                    Fields::Unnamed(..) => quote! {
                        Self::#ident(x) => x.span(),
                    },
                    Fields::Unit => quote! {
                        Self::#ident => unimplemented!(),
                    },
                    _ => unimplemented!("enum variant with named fields is not supported"),
                }
            });
            quote! {
                impl #impl_generics crate::pos::Spanned for #name #ty_generics #where_clause {
                    fn span(&self) -> &Span {
                        match self {
                            #(#variants)*
                        }
                    }
                }
            }
        }
        _ => unimplemented!(),
    };

    generated.into()
}

#[cfg(feature = "span_ignored_eq")]
#[proc_macro_derive(SpanIgnoredEq)]
pub fn span_ignored_eq_derive(input: TokenStream) -> TokenStream {
    use syn::DataStruct;

    let ast: DeriveInput = syn::parse(input).unwrap();
    let name = &ast.ident;
    let (impl_generics, ty_generics, where_clause) = ast.generics.split_for_impl();

    let generated = match &ast.data {
        Data::Struct(DataStruct {
            fields: Fields::Named(fields),
            ..
        }) => {
            let comparions = fields
                .named
                .iter()
                .filter_map(|field| field.ident.as_ref())
                .filter(|ident| *ident != "span")
                .map(|ident| quote! { && self.#ident.span_ignored_eq(&other.#ident) });
            quote! {
                impl #impl_generics crate::SpanIgnoredEq for #name #ty_generics #where_clause {
                    #[must_use]
                    fn span_ignored_eq(&self, other: &Self) -> bool {
                        true #(#comparions)*
                    }
                }
            }
        }
        Data::Enum(data_enum) => {
            let variants = data_enum.variants.iter().map(|variant| {
                let ident = &variant.ident;
                let fields = &variant.fields;
                match fields {
                    Fields::Unnamed(..) => quote! {
                        (Self::#ident(a), Self::#ident(b)) => a.span_ignored_eq(&b),
                    },
                    Fields::Unit => quote! {
                        (Self::#ident, Self::#ident) => true,
                    },
                    _ => unimplemented!("enum variant with named fields is not supported"),
                }
            });
            quote! {
                impl #impl_generics crate::SpanIgnoredEq for #name #ty_generics #where_clause {
                    #[must_use]
                    fn span_ignored_eq(&self, other: &Self) -> bool {
                        match (self, other) {
                            #(#variants)*
                            _ => false,
                        }
                    }
                }
            }
        }
        _ => unimplemented!(),
    };

    generated.into()
}
