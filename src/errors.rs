use annotate_snippets::{AnnotationKind, Level, Renderer, Snippet};

use crate::ast::Span;

pub fn print_errors(sources: &[String], errors: Vec<(String, Span)>) {
    let mut by_file: std::collections::HashMap<usize, Vec<(String, Span)>> =
        std::collections::HashMap::new();
    for (error, span) in errors {
        by_file.entry(span.file_id).or_default().push((error, span));
    }
    let mut files: Vec<_> = by_file.into_iter().collect();
    files.sort_by_key(|(file_id, _)| *file_id);
    for (file_id, errors) in files {
        let text = sources.get(file_id).map_or("", String::as_str);
        let mut s = Snippet::source(text);
        s = s.annotations(errors.iter().map(|(error, span)| {
            AnnotationKind::Primary
                .span(span.start..span.end)
                .label(error)
        }));
        let report = Level::ERROR.primary_title("Khaki Error").element(s);
        eprintln!("{}", Renderer::styled().render(&[report]));
    }
}
