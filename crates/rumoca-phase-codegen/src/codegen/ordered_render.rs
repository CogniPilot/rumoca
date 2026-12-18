//! Render independent partials without changing their presentation order.

use minijinja::{Error, State, Value};
use rayon::prelude::*;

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
        .map(|item| template.render(minijinja::context! { item => item, options => &options }))
        .collect::<Vec<_>>();
    let mut rendered = String::new();
    for section in sections {
        rendered.push_str(&section?);
    }
    Ok(rendered)
}
