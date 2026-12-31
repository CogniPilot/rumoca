import { marked } from 'marked';
import { cleanHtml, DOCUMENTATION_POLICY, MARKDOWN_POLICY } from './html_cleaner.js';

marked.use({
  gfm: true,
  breaks: false,
});

export function renderMarkdownHtml(markdown) {
  return cleanHtml(marked.parse(String(markdown || '')), MARKDOWN_POLICY);
}

export function renderDocumentationHtml(html) {
  return cleanHtml(html, DOCUMENTATION_POLICY);
}
