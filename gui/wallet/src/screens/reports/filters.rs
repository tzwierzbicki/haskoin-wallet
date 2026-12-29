use crate::screens::ledger::tag;
use adw::prelude::*;
use gtk::{gio, glib};
use hw_client::{ReportFilter, TagUsage};

#[derive(Clone)]
pub(super) struct Choice {
    pub(super) filter: ReportFilter,
    pub(super) color: Option<String>,
    pub(super) available: bool,
}

impl Choice {
    fn label(&self, decorate: bool) -> String {
        match &self.filter {
            ReportFilter::All => "All".into(),
            ReportFilter::Untagged => "Untagged".into(),
            ReportFilter::Tag(name) | ReportFilter::AddressTag(name) => {
                let title = if self.available {
                    "Tag"
                } else {
                    "Unavailable tag"
                };
                let name = if decorate {
                    tag::name(name, self.color.as_deref())
                } else {
                    name.clone()
                };
                format!("{title}  ·  {name}")
            }
        }
    }
}

pub(super) fn selected(picker: &adw::ComboRow) -> Option<Choice> {
    let item = picker
        .selected_item()
        .and_downcast::<glib::BoxedAnyObject>()?;
    Some(item.borrow::<Choice>().clone())
}

pub(super) fn picker(tags: &[TagUsage], previous: Option<Choice>) -> adw::ComboRow {
    let mut choices: Vec<_> = [ReportFilter::All, ReportFilter::Untagged]
        .into_iter()
        .map(|filter| Choice {
            filter,
            color: None,
            available: true,
        })
        .chain(tags.iter().map(|tag| Choice {
            filter: ReportFilter::Tag(tag.name.clone()),
            color: tag.color.clone(),
            available: true,
        }))
        .collect();
    let position = previous.map_or(0, |mut old| {
        choices
            .iter()
            .position(|choice| choice.filter == old.filter)
            .unwrap_or_else(|| {
                // Keep the previous colour if the tag disappears. The form
                // blocks Preview until the user selects an available filter.
                old.available = false;
                choices.push(old);
                choices.len() - 1
            })
    });
    let model = gio::ListStore::new::<glib::BoxedAnyObject>();
    for choice in choices {
        model.append(&glib::BoxedAnyObject::new(choice));
    }
    // Search the literal names. Only the label factory needs markup.
    let expression = gtk::ClosureExpression::new::<String>(
        [] as [gtk::Expression; 0],
        glib::closure_local!(|item: glib::BoxedAnyObject| item.borrow::<Choice>().label(false)),
    );
    let render = |item: &glib::Object| {
        item.downcast_ref::<glib::BoxedAnyObject>()
            .expect("report filter")
            .borrow::<Choice>()
            .label(true)
    };
    let picker = adw::ComboRow::builder()
        .title("Include")
        .expression(expression)
        .factory(&tag::factory(None, 40, render))
        .model(&model)
        .selected(position as u32)
        .enable_search(true)
        .search_match_mode(gtk::StringFilterMatchMode::Substring)
        .use_markup(false)
        .build();
    picker.set_list_factory(Some(&tag::factory(Some(picker.upcast_ref()), 44, render)));
    picker
}
