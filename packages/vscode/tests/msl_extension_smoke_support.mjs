export function findMslCompletionProbe(sourceText) {
  const preferredProbe = "Modelica.Electrical.Analog.Basic.Ground";
  const preferredOffset = sourceText.indexOf(preferredProbe);
  if (preferredOffset >= 0) {
    return {
      probeText: "Modelica.",
      probeOffset: preferredOffset,
    };
  }

  const fallbackProbe = "Modelica.";
  const fallbackOffset = sourceText.indexOf(fallbackProbe);
  if (fallbackOffset < 0) {
    throw new Error(`expected fixture to contain ${fallbackProbe}`);
  }
  return {
    probeText: fallbackProbe,
    probeOffset: fallbackOffset,
  };
}

export function findMslNavigationProbe(sourceText) {
  const preferredPath = "Modelica.Electrical.Analog.Basic.Ground";
  const preferredLabel = "Ground";
  const preferredOffset = sourceText.indexOf(preferredPath);
  if (preferredOffset >= 0) {
    return {
      probeOffset: preferredOffset + preferredPath.lastIndexOf(preferredLabel),
      expectedLabel: preferredLabel,
    };
  }

  const fallback = sourceText.match(/\bModelica(?:\.[A-Z][A-Za-z0-9_]*)+\b/);
  if (!fallback?.[0]) {
    throw new Error("expected fixture to contain a qualified Modelica symbol");
  }
  const probePath = fallback[0];
  const expectedLabel = probePath.split(".").at(-1);
  if (!expectedLabel) {
    throw new Error("qualified Modelica symbol should have a terminal segment");
  }
  return {
    probeOffset: fallback.index + probePath.lastIndexOf(expectedLabel),
    expectedLabel,
  };
}

export function collectDocumentCompletionTimings(rawTimings, documentPath) {
  const timings = rawTimings
    .trim()
    .split("\n")
    .filter(Boolean)
    .map((line) => JSON.parse(line))
    .filter((entry) => entry.uri === documentPath);

  const summary = {};
  // The suite requests exactly three completions. Same-document rows have no
  // operation ID, so an extra row makes the stage assignment ambiguous.
  if (timings.length > 3) {
    throw new Error(`ambiguous completion timings for ${documentPath}: got ${timings.length}`);
  }
  if (timings.length === 3) {
    summary.sourceRootStageTimings = timings[0];
    summary.coldStageTimings = timings[1];
    summary.warmStageTimings = timings[2];
  } else if (timings.length >= 2) {
    summary.coldStageTimings = timings[0];
    summary.warmStageTimings = timings[1];
  } else if (timings.length >= 1) {
    summary.coldStageTimings = timings[0];
  }
  if (timings.length >= 1) {
    summary.latestStageTimings = timings[timings.length - 1];
  }
  return summary;
}

export function collectHoverText(hovers) {
  if (!Array.isArray(hovers)) {
    return "";
  }
  return hovers
    .flatMap((hover) => hoverContentsParts(hover?.contents))
    .join("\n");
}

export function collectDefinitionUris(definitions) {
  if (!Array.isArray(definitions)) {
    return [];
  }
  return definitions
    .map((item) => normalizeUri(item?.targetUri ?? item?.uri ?? null))
    .filter(Boolean);
}

export function assertMslCompletionCacheProof(summary, documentPath) {
  // A legacy two-row log can be inspected, but cannot prove all three calls.
  assertCacheStage(summary.sourceRootStageTimings, documentPath, "source-root load", false);
  assertCacheStage(summary.coldStageTimings, documentPath, "cold completion", true);
  assertCacheStage(summary.warmStageTimings, documentPath, "warm completion", true);
}

function assertCacheStage(entry, documentPath, stage, requireReuse) {
  if (!entry || entry.uri !== documentPath) {
    throw new Error(`expected ${stage} timing for ${documentPath}`);
  }
  if (entry.requestWasStale !== false) {
    throw new Error(`${stage} requires a fresh completion request`);
  }
  if (!Number.isSafeInteger(entry.classNameCountAfterEnsure) || entry.classNameCountAfterEnsure < 1) {
    throw new Error(`${stage} should have cached class names available`);
  }
  const delta = entry.sessionCacheDelta;
  const hits = delta?.namespace_completion_cache_hits;
  if (!Number.isSafeInteger(hits) || hits < 1) {
    throw new Error(`${stage} should hit the namespace completion cache`);
  }
  if (delta.namespace_completion_cache_misses !== 0) {
    throw new Error(`${stage} should not miss the namespace completion cache`);
  }
  if (requireReuse && delta.source_root_files_parsed !== 0) {
    throw new Error(`${stage} should not reparse source-root files`);
  }
  if (entry.builtResolvedTree !== false) {
    throw new Error(`${stage} should not build a resolved tree`);
  }
  if (delta.standard_resolved_builds !== 0) {
    throw new Error(`${stage} should avoid standard resolved builds`);
  }
  if (delta.semantic_navigation_builds !== 0) {
    throw new Error(`${stage} should avoid semantic navigation builds`);
  }
}

function hoverContentsParts(contents) {
  if (typeof contents === "string") {
    return [contents];
  }
  if (Array.isArray(contents)) {
    return contents.flatMap((part) => hoverContentsParts(part));
  }
  if (contents && typeof contents === "object") {
    if (typeof contents.value === "string") {
      return [contents.value];
    }
    if (typeof contents.language === "string" && typeof contents.value === "string") {
      return [contents.value];
    }
  }
  return [];
}

function normalizeUri(value) {
  if (typeof value === "string") {
    return value;
  }
  if (value && typeof value === "object" && typeof value.toString === "function") {
    const rendered = value.toString();
    if (rendered && rendered !== "[object Object]") {
      return rendered;
    }
  }
  return null;
}
