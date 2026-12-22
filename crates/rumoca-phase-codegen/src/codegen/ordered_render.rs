//! Render independent partials without changing their presentation order.
//!
//! Each partial renders in a state of its own, so its record of the Real
//! extremum helpers it calls is handed to the file it is printed into.

use minijinja::{Error, State, Value};
use rayon::prelude::*;

use super::real_extremum::PrintedExtrema;

pub(super) fn render_items_in_order(
    state: &State<'_, '_>,
    partial: &str,
    items: Value,
    options: Value,
) -> Result<String, Error> {
    let template = state.env().get_template(partial)?;
    let items = items.try_iter()?.collect::<Vec<_>>();
    let sections = items
        .into_par_iter()
        .map(|item| {
            let partial = template
                .render_captured(minijinja::context! { item => item, options => &options })?;
            let called = PrintedExtrema::of(partial.state()).called();
            Ok::<_, Error>((partial.into_output(), called))
        })
        .collect::<Vec<_>>();
    let mut rendered = String::new();
    let printed = PrintedExtrema::of(state);
    for section in sections {
        let (text, called) = section?;
        rendered.push_str(&text);
        printed.merge(called)?;
    }
    Ok(rendered)
}
