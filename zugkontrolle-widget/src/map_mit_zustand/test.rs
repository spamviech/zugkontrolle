//! Tests für den Erhalt des Widget-Zustands beim Neuzeichnen.

use super::*;

struct Probe(f32);

impl Widget<(), (), ()> for Probe {
    fn size(&self) -> Size<Length> {
        Size::new(Length::Fixed(self.0), Length::Fixed(1.))
    }

    fn layout(
        &mut self,
        _tree: &mut Tree,
        _renderer: &(),
        _limits: &layout::Limits,
    ) -> layout::Node {
        layout::Node::new(Size::new(self.0, 1.))
    }

    fn draw(
        &self,
        _tree: &Tree,
        _renderer: &mut (),
        _theme: &(),
        _style: &renderer::Style,
        _layout: Layout<'_>,
        _cursor: mouse::Cursor,
        _viewport: &Rectangle,
    ) {
    }
}

fn widget(initial: u8) -> MapMitZustand<'static, u8, (), (), (), ()> {
    MapMitZustand::neu(
        initial,
        |zustand| Element::new(Probe(f32::from(*zustand))),
        |(), _zustand| Vec::new(),
    )
}

#[test]
fn neu_aufgebautes_widget_zeigt_den_bearbeiteten_zustand() {
    let original = widget(1);
    let original_widget: &dyn Widget<Vec<()>, (), ()> = &original;
    let mut tree = Tree::new(original_widget);
    tree.state.downcast_mut::<GespeicherterZustand<u8>>().aktuell = 42;

    // Wie beim Anzeigen und Schließen einer MessageBox wird die View neu erstellt.
    let mut neu = widget(1);
    let neu_widget: &dyn Widget<Vec<()>, (), ()> = &neu;
    tree.diff(neu_widget);
    let limits = layout::Limits::new(Size::ZERO, Size::new(100., 100.));
    let node = neu.layout(&mut tree, &(), &limits);
    assert_eq!(node.size().width, 42.);
    assert_eq!(tree.state.downcast_ref::<GespeicherterZustand<u8>>().aktuell, 42);

    // Ein tatsächlich geänderter Startwert (z.B. Bearbeiten eines anderen Eintrags)
    // muss dagegen übernommen werden.
    let mut anderer_startwert = widget(7);
    let anderer_widget: &dyn Widget<Vec<()>, (), ()> = &anderer_startwert;
    tree.diff(anderer_widget);
    let anderer_node = anderer_startwert.layout(&mut tree, &(), &limits);
    assert_eq!(anderer_node.size().width, 7.);
}
