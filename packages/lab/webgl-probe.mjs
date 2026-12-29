import assert from 'node:assert/strict';

/** Refuses a browser that cannot draw the pages: a check of a WebGL page fails loudly, never by a timeout. */
export async function requireWebGL2(browser) {
  const page = await browser.newPage();
  try {
    const renderer = await page.evaluate(() => {
      const gl = document.createElement('canvas').getContext('webgl2');
      if (!gl) return null;
      const info = gl.getExtension('WEBGL_debug_renderer_info');
      return info ? gl.getParameter(info.UNMASKED_RENDERER_WEBGL) : 'unnamed renderer';
    });
    assert.ok(renderer, 'no WebGL2 context in this browser (' + browser.version() + '); the City and Ocean pages cannot draw.'
      + ' Set PLAYWRIGHT_CHROMIUM_ARGS for a software renderer, or run on a runner with a GPU.');
    console.log('WebGL2: ' + renderer);
  } finally {
    await page.close();
  }
}
