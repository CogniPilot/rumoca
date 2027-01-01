// Keeps an allowed set of HTML elements and attributes. Everything else goes:
// an unknown element is replaced by its children, and an element whose text is
// not prose is dropped with its content.

const TEXT_TAGS = [
  'a', 'blockquote', 'br', 'code', 'dd', 'del', 'div', 'dl', 'dt', 'em',
  'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'hr', 'img', 'li', 'ol', 'p', 'pre',
  'span', 'strong', 'table', 'tbody', 'td', 'th', 'thead', 'tr', 'ul',
];

const DROPPED_TAGS = new Set([
  'embed', 'iframe', 'math', 'noembed', 'noframes', 'noscript', 'object',
  'plaintext', 'script', 'select', 'style', 'svg', 'template', 'textarea',
  'title', 'xmp',
]);

const URI_ATTRIBUTES = new Set(['href', 'src']);

export const MARKDOWN_POLICY = {
  tags: new Set(TEXT_TAGS),
  attributes: new Map([
    ['a', new Set(['href', 'title'])],
    ['img', new Set(['alt', 'src', 'title'])],
    ['code', new Set(['class'])],
  ]),
  links: true,
};

const CELL_ATTRIBUTES = ['align', 'bgcolor', 'colspan', 'rowspan', 'valign', 'width'];

// Modelica documentation is HTML 4 written over decades, so the presentational
// elements and table attributes are part of it.
export const DOCUMENTATION_POLICY = {
  tags: new Set([
    ...TEXT_TAGS,
    'abbr', 'address', 'b', 'big', 'caption', 'center', 'cite', 'col',
    'colgroup', 'dfn', 'figcaption', 'figure', 'font', 'i', 'ins', 'kbd', 'q',
    's', 'samp', 'small', 'strike', 'sub', 'sup', 'tfoot', 'tt', 'u', 'var',
  ]),
  attributes: new Map([
    ['a', new Set(['title'])],
    ['img', new Set(['align', 'alt', 'border', 'height', 'src', 'title', 'width'])],
    ['code', new Set(['class'])],
    ['font', new Set(['color', 'face', 'size'])],
    ['ol', new Set(['start', 'type'])],
    ['p', new Set(['align'])],
    ['table', new Set(['align', 'bgcolor', 'border', 'cellpadding', 'cellspacing', 'width'])],
    ['tr', new Set(['align', 'bgcolor', 'valign'])],
    ['td', new Set(CELL_ATTRIBUTES)],
    ['th', new Set(CELL_ATTRIBUTES)],
    ['col', new Set(['align', 'span', 'width'])],
  ]),
  links: false,
};

const HTML_NAMESPACE = 'http://www.w3.org/1999/xhtml';

function isAllowedUri(value) {
  const trimmed = String(value || '').trim();
  if (!trimmed) {
    return false;
  }
  if (
    trimmed.startsWith('#')
    || trimmed.startsWith('/')
    || trimmed.startsWith('./')
    || trimmed.startsWith('../')
  ) {
    return true;
  }
  try {
    const parsed = new URL(trimmed, 'https://rumoca.local/');
    return ['http:', 'https:', 'mailto:'].includes(parsed.protocol)
      || (parsed.protocol === 'data:' && /^data:image\/(?:png|jpe?g|gif|webp);/i.test(trimmed));
  } catch {
    return false;
  }
}

function cleanLink(element, policy) {
  if (policy.links) {
    element.setAttribute('rel', 'noreferrer noopener');
    return;
  }
  const target = (element.getAttribute('href') || '').trim();
  element.removeAttribute('href');
  if (target) {
    element.setAttribute('title', `Link disabled in WASM editor: ${target}`);
  }
  element.setAttribute('class', 'doc-link-disabled');
}

function cleanElement(element, policy) {
  const tag = element.localName.toLowerCase();
  if (DROPPED_TAGS.has(tag)) {
    element.remove();
    return;
  }
  if (element.namespaceURI !== HTML_NAMESPACE || !policy.tags.has(tag)) {
    element.replaceWith(...element.childNodes);
    return;
  }

  if (tag === 'a') {
    cleanLink(element, policy);
  }
  const allowed = policy.attributes.get(tag) || new Set();
  for (const attribute of [...element.attributes]) {
    const name = attribute.name.toLowerCase();
    const own = tag === 'a' && name === (policy.links ? 'rel' : 'class');
    if (!own && !allowed.has(name)) {
      element.removeAttribute(attribute.name);
    } else if (URI_ATTRIBUTES.has(name) && !isAllowedUri(attribute.value)) {
      element.removeAttribute(attribute.name);
    }
  }
}

export function cleanHtml(html, policy) {
  const template = document.createElement('template');
  template.innerHTML = String(html || '');
  const walker = document.createTreeWalker(
    template.content, NodeFilter.SHOW_ELEMENT | NodeFilter.SHOW_COMMENT);
  const nodes = [];
  while (walker.nextNode()) {
    nodes.push(walker.currentNode);
  }
  for (const node of nodes) {
    if (node.nodeType === Node.COMMENT_NODE) {
      node.remove();
    } else {
      cleanElement(node, policy);
    }
  }
  return template.innerHTML;
}
