// Builds the views that list classes and models by name. A quoted Modelica
// name may hold any character, so names are set as text and values of elements
// and never pass through markup or a handler's source.

export function fillModelSelect(select, models) {
    const options = models.length === 0
        ? [new Option('-- No models --', '')]
        : models.map((model) => new Option(model, model));
    select.replaceChildren(...options);
}

function button(className, text, title) {
    const element = document.createElement('button');
    element.className = className;
    element.textContent = text;
    element.title = title;
    return element;
}

export function classTreeRows(nodes, { isExpanded, selectedName, onToggle, onSelect }, depth = 0) {
    const rows = [];
    for (const node of nodes) {
        const name = String(node.qualified_name || '');
        const children = node.children || [];
        const expanded = children.length > 0 && isExpanded(name);

        const row = document.createElement('div');
        row.className = 'class-tree-row';
        row.classList.toggle('selected', selectedName === name);
        row.style.paddingLeft = `${depth * 14 + 4}px`;

        const toggle = children.length > 0
            ? button('tree-toggle', expanded ? '▾' : '▸', 'Expand/collapse')
            : button('tree-toggle', '•', 'Leaf class');
        toggle.disabled = children.length === 0;
        toggle.addEventListener('click', (event) => {
            event.stopPropagation();
            onToggle(name);
        });

        const item = button('tree-item', String(node.name ?? ''), name);
        item.addEventListener('click', () => onSelect(name));

        const kind = document.createElement('span');
        kind.className = 'tree-kind';
        kind.textContent = node.partial ? `${node.class_type} partial` : String(node.class_type ?? '');

        row.append(toggle, item, kind);
        rows.push(row);
        if (expanded) {
            rows.push(...classTreeRows(children, { isExpanded, selectedName, onToggle, onSelect }, depth + 1));
        }
    }
    return rows;
}
