'use strict';

const MARKER = '<!-- rumoca-msl-quality-summary -->';
const COMMENT_LIMIT = 60_000;

// The artifact keeps every row. Only shorten the posted copy, starting with
// the largest table and preserving its heading and backend counts.
function publishedBody(body, context, fallback) {
  if (body.length < COMMENT_LIMIT) return body;
  const { serverUrl, repo: { owner, repo }, runId } = context;
  const url = `${serverUrl}/${owner}/${repo}/actions/runs/${runId}`;
  const note = `Find the complete report, \`msl_pr_comment.md\`, in [this run's \`msl-compatibility-report\` artifact](${url}).`;
  const tables = body.match(/<!-- rumoca-msl-slower-rows -->[\s\S]*?<!-- \/rumoca-msl-slower-rows -->/g) ?? [];
  for (const table of tables.sort((a, b) => b.length - a.length)) {
    body = body.replace(table, () => note);
    if (body.length < COMMENT_LIMIT) return body;
  }
  return fallback ?? `${MARKER}\n### MSL Quality Gate Summary\n\n${note}`;
}

// `issueNumber` defaults to the triggering pull request; a `workflow_run`
// publisher passes the number it resolved for the completed run's head.
module.exports = async function upsertMslPrComment({
  github,
  context,
  body,
  fallback,
  issueNumber = context.payload.pull_request?.number,
}) {
  if (!body.includes(MARKER) || (fallback !== undefined && !fallback.includes(MARKER))) {
    throw new Error(`Refusing to publish MSL PR comment: missing ${MARKER}`);
  }
  if (!Number.isInteger(issueNumber)) {
    throw new Error('Refusing to publish MSL PR comment: no pull request number');
  }

  body = publishedBody(body, context, fallback);
  const { owner, repo } = context.repo;
  const issue_number = issueNumber;
  const comments = await github.paginate(github.rest.issues.listComments, {
    owner,
    repo,
    issue_number,
    per_page: 100,
  });
  const previous = comments.find(comment =>
    comment.user?.type === 'Bot' && comment.body?.includes(MARKER)
  );
  if (previous) {
    await github.rest.issues.updateComment({
      owner,
      repo,
      comment_id: previous.id,
      body,
    });
    return;
  }
  await github.rest.issues.createComment({ owner, repo, issue_number, body });
};
