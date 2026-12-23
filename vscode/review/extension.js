'use strict';
// Review: magit-style code review in vscode and Cursor.
//
// review.menu asks what to review, one key per choice, magit's way: the
// branch since its closest ancestor, the last commit, staged or unstaged
// changes, or any two revisions. The Review view, in the Source Control
// sidebar, then lists the commits and the files changed, expanded. A file
// opens as a two-column diff, and review.nextFile and review.previousFile
// step through the files from inside the diff, review.nextChange and
// review.previousChange through its hunks, stopping at the ends. The keys
// are in the user's keybindings, not here (vscode/readme.txt).
//
// It runs where the repository is -- extensionKind workspace, so on the
// remote host for a remote window -- and calls git itself; the built-in git
// extension only lends its git: URIs, the ones Source Control opens diffs
// with, so a diff of ours is the same as one opened there. Plain JavaScript,
// no dependencies, so the files themselves are the package.

const vscode = require('vscode');
const cp = require('child_process');
const fs = require('fs');
const path = require('path');

// git's empty tree: the left side of the first commit.
const EMPTY_TREE = '4b825dc642cb6eb9a060e54bf8d69288fbee4904';

let gitApi;          // the built-in git extension's API, version 1
let review;          // what is under review; see makeReview
const history = [];  // the reviews review.back returns to
let tree;            // the Review view
const treeChanged = new vscode.EventEmitter();

function git(root, args) {
    return new Promise((resolve, reject) => {
        cp.execFile('git', args, { cwd: root, maxBuffer: 64 * 1024 * 1024 },
            (err, stdout, stderr) => {
                if (err) reject(new Error((stderr || err.message).trim()));
                else resolve(stdout);
            });
    });
}

async function sha(root, rev) {
    return (await git(root, ['rev-parse', '--verify', '-q', `${rev}^{commit}`])).trim();
}

async function api() {
    if (!gitApi) {
        const ext = vscode.extensions.getExtension('vscode.git');
        if (!ext) throw new Error('the built-in git extension is missing');
        gitApi = (ext.isActive ? ext.exports : await ext.activate()).getAPI(1);
    }
    return gitApi;
}

// The repository of the active editor, else the only one open, else asked.
async function pickRoot() {
    const a = await api();
    const uri = vscode.window.activeTextEditor?.document.uri;
    const repo = (uri && a.getRepository(uri))
        || (a.repositories.length === 1 ? a.repositories[0] : undefined);
    if (repo) return repo.rootUri.fsPath;
    if (!a.repositories.length) throw new Error('no git repository is open');
    const pick = await vscode.window.showQuickPick(
        a.repositories.map(r => ({
            label: path.basename(r.rootUri.fsPath),
            description: r.rootUri.fsPath,
        })),
        { placeHolder: 'Which repository?' });
    return pick?.description;
}

// A side of a comparison: a commit, the index or the working tree.
const commit = ref => ({ type: 'commit', ref });
const INDEX = { type: 'index' };
const WORKTREE = { type: 'worktree' };

// The closest ancestor: of the merge bases of HEAD with the other branches
// -- local ones that track a remote, their upstreams and origin's default
// branch -- the one with the fewest commits between it and HEAD, counted
// along HEAD's first parents, the branch's own line of work. So a branch
// stacked on another starts where that one ends, and one with main merged in
// starts at the merge, as a pull request's diff would. That count stops at
// the merge, though: every merge base on main's side of it, from where the
// branch forked to the commit merged in, is as many first parents back. Of
// those the newest is the one, which has the fewest commits between it and
// HEAD in all. The current branch and its own upstream are left out, and so
// is any branch that contains HEAD.
//
// A local branch that tracks nothing is taken for scratch, not a base: one
// started from this branch's own history -- a bookmark at an older head, a
// side commit -- looks to git just like a stacked branch's parent, only
// nearer, so it beats every real base. Worktrees share their branches, so
// another worktree's scratch turns up here too. Such branches count only
// when no other one gives a merge base, as in a repository without a remote;
// so a parent not yet pushed, with no upstream set, loses to main, and the r
// choice reaches it.
async function forkPoint(root) {
    const head = await sha(root, 'HEAD');
    const current = (await git(root, ['symbolic-ref', '--short', '-q', 'HEAD'])
        .catch(() => '')).trim();
    const own = new Set([current]);
    if (current) {
        const up = (await git(root, ['rev-parse', '--abbrev-ref', `${current}@{upstream}`])
            .catch(() => '')).trim();
        if (up) own.add(up);
    }
    const names = new Set();
    const scratch = new Set();
    const refs = await git(root, ['for-each-ref', '--no-contains', 'HEAD',
        '--format=%(refname:short)%09%(upstream:short)', 'refs/heads']);
    for (const line of refs.split('\n')) {
        const [name, up] = line.split('\t');
        if (name && up) names.add(name).add(up);
        else if (name) scratch.add(name);
    }
    const def = (await git(root, ['symbolic-ref', '--short', '-q', 'refs/remotes/origin/HEAD'])
        .catch(() => '')).trim();
    if (def) names.add(def);
    for (const set of [names, scratch]) {
        for (const name of [...set]) {
            if (own.has(name) || name.endsWith(`/${current}`)) set.delete(name);
        }
    }

    const best = await closest(root, head, names, def) ?? await closest(root, head, scratch, def);
    if (!best) throw new Error('no other branch to measure this one from');
    return best;
}

// Of the branches named, the one forkPoint above wants, or undefined if none
// gives a merge base short of HEAD.
async function closest(root, head, names, def) {
    const measured = await Promise.all([...names].map(async name => {
        try {
            const base = (await git(root, ['merge-base', head, name])).trim();
            if (base === head) return undefined;  // it contains HEAD
            const n = Number(await git(root, ['rev-list', '--count', '--first-parent', `${base}..${head}`]));
            const total = Number(await git(root, ['rev-list', '--count', `${base}..${head}`]));
            const tip = await sha(root, name);
            return { name, base, n, total, atTip: tip === base ? 0 : 1 };
        } catch {
            return undefined;
        }
    }));
    // On a tie, the branch that ends right there names it best: a branch
    // with main merged in shares main's merge base, but main is the one.
    // Failing that, origin's default branch does, which has moved on.
    return measured.filter(Boolean).sort((a, b) => a.n - b.n || a.total - b.total
        || a.atTip - b.atTip || (b.name === def) - (a.name === def))[0];
}

async function parent(root, rev) {
    return sha(root, `${rev}^`).catch(() => EMPTY_TREE);
}

// "A B", "A..B" or "A...B", the last from their merge base; a single
// revision is compared with the working tree, as magit does.
async function revisions(root) {
    const text = await vscode.window.showInputBox({
        title: 'Review revisions',
        prompt: 'A B, A..B, or A...B for B since its merge base with A; one revision compares it with the working tree',
        placeHolder: 'main...HEAD',
    });
    if (!text?.trim()) return undefined;
    const s = text.trim();
    let m;
    if ((m = s.match(/^(\S+?)\.\.\.(\S+)$/))) {
        const right = await sha(root, m[2]);
        const left = (await git(root, ['merge-base', await sha(root, m[1]), right])).trim();
        return { label: s, left: commit(left), right: commit(right) };
    }
    const parts = (m = s.match(/^(\S+?)\.\.(\S+)$/)) ? [m[1], m[2]] : s.split(/\s+/);
    if (parts.length === 1) {
        return { label: `${s} ↔ working tree`, left: commit(await sha(root, parts[0])), right: WORKTREE };
    }
    if (parts.length !== 2) throw new Error(`can't read "${s}" as two revisions`);
    return { label: s, left: commit(await sha(root, parts[0])), right: commit(await sha(root, parts[1])) };
}

// The menu, in order. A choice's run gives the review's label and sides.
const CHOICES = [
    {
        key: 'b', title: 'Branch', detail: 'since its closest ancestor, to HEAD',
        run: async root => {
            const f = await forkPoint(root);
            return { label: `${f.name}…HEAD`, left: commit(f.base), right: commit(await sha(root, 'HEAD')) };
        },
    },
    {
        key: 'B', title: 'Branch and uncommitted', detail: 'since its closest ancestor, to the working tree',
        run: async root => {
            const f = await forkPoint(root);
            return { label: `${f.name}…working tree`, left: commit(f.base), right: WORKTREE };
        },
    },
    {
        key: 'c', title: 'Last commit', detail: 'HEAD',
        run: async root => {
            const head = await sha(root, 'HEAD');
            return { label: `HEAD (${head.slice(0, 8)})`, left: commit(await parent(root, head)), right: commit(head) };
        },
    },
    {
        key: 's', title: 'Staged', detail: 'the index against HEAD',
        run: async root => ({ label: 'staged', left: commit(await sha(root, 'HEAD')), right: INDEX }),
    },
    {
        key: 'u', title: 'Unstaged', detail: 'the working tree against the index',
        run: async () => ({ label: 'unstaged', left: INDEX, right: WORKTREE }),
    },
    {
        key: 'w', title: 'Uncommitted', detail: 'staged and unstaged, the working tree against HEAD',
        run: async root => ({ label: 'uncommitted', left: commit(await sha(root, 'HEAD')), right: WORKTREE }),
    },
    {
        key: 'r', title: 'Revisions…', detail: 'any two, typed',
        run: revisions,
    },
];

function diffArgs(left, right) {
    if (left.type === 'index') return ['diff'];
    if (right.type === 'index') return ['diff', '--cached', left.ref];
    if (right.type === 'worktree') return ['diff', left.ref];
    return ['diff', left.ref, right.ref];
}

async function listFiles(root, left, right) {
    const out = await git(root, [...diffArgs(left, right), '--name-status', '-M', '-z']);
    const t = out.split('\0');
    const files = [];
    for (let i = 0; i < t.length && t[i];) {
        const status = t[i++];
        if (status[0] === 'R' || status[0] === 'C') {
            files.push({ status: status[0], oldPath: t[i++], path: t[i++] });
        } else {
            files.push({ status: status[0], path: t[i++] });
        }
    }
    if (right.type === 'worktree') {
        const untracked = await git(root, ['ls-files', '--others', '--exclude-standard', '-z']);
        for (const p of untracked.split('\0')) if (p) files.push({ status: 'U', path: p });
    }
    return files;
}

// The lines each file of a review adds and deletes, filled in after the
// review shows, and the view drawn again with them: the names cost git next
// to nothing, the counts a diff of every file, some 40 s for 15000 files.
// The reviews shown share the files they were made with, so this finds its
// own by them.
async function countLines(root, left, right, files) {
    const stat = await git(root, [...diffArgs(left, right), '--numstat', '-M', '-z']).catch(() => '');
    const counts = numstat(stat);
    await Promise.all(files.map(async f => {
        Object.assign(f, f.status === 'U' ? await lineCount(path.join(root, f.path)) : counts.get(f.path));
    }));
    if (review?.files === files && review.fileGroup) {
        review.fileGroup.description = delta(total(files));
        treeChanged.fire(review.fileGroup);
    }
}

function total(files) {
    return files.reduce((t, f) => f.added === undefined ? t
        : { added: t.added + f.added, deleted: t.deleted + f.deleted }, { added: 0, deleted: 0 });
}

// git's --numstat -z: the lines added and deleted in each file, by its path,
// the new one for a rename or copy, whose record has an empty path followed
// by the old and the new one; "-" for both is a binary file.
function numstat(out) {
    const counts = new Map();
    const t = out.split('\0');
    for (let i = 0; i < t.length && t[i];) {
        const m = t[i++].match(/^(-|\d+)\t(-|\d+)\t(.*)$/s);
        if (!m) continue;
        const file = m[3] || (i++, t[i++]);
        counts.set(file, m[1] === '-' ? { binary: true } : { added: Number(m[1]), deleted: Number(m[2]) });
    }
    return counts;
}

// An untracked file's lines, all of them added: none counted for a binary
// file, nor for one too big to read for this.
async function lineCount(file) {
    try {
        if ((await fs.promises.stat(file)).size > 8 << 20) return {};
        const data = await fs.promises.readFile(file);
        if (data.includes(0)) return { binary: true };
        let n = 0;
        for (const b of data) if (b === 10) n++;
        if (data.length && data[data.length - 1] !== 10) n++;
        return { added: n, deleted: 0 };
    } catch {
        return {};
    }
}

// "+12 -3", or "binary", or nothing where a file wasn't counted.
function delta(c) {
    return c.binary ? 'binary' : c.added === undefined ? '' : `+${c.added} -${c.deleted}`;
}

// GitHub's diffstat as a counted file's icon: five blocks, green for the
// added lines' share and red for the deleted, grey for the rest where fewer
// than five lines changed. Squares would shrink to a dotted line in the 16 px
// an icon gets, so they stand tall as bars. A tree row's text takes no colour
// of its own, so the numbers stay in the description and the colours go
// here. Each pattern is an SVG per theme, written at its first use in a
// session to the extension's storage, on the host it runs on; the window
// loads it from there like any of an extension's files.
const DIFFSTAT = {
    light: { added: '#1a7f37', deleted: '#cf222e', none: '#d0d7de' },
    dark: { added: '#3fb950', deleted: '#f85149', none: '#484f58' },
};
let iconDir;              // the extension's storage, set by activate
const written = new Set();
function diffstatIcon(f) {
    const changed = f.added + f.deleted;
    const colored = Math.min(5, changed);
    let green = changed ? Math.round(colored * f.added / changed) : 0;
    if (f.added && !green) green = 1;
    if (f.deleted && green === colored) green--;  // a deletion shows, however few
    const red = colored - green;
    const icon = {};
    for (const theme of ['light', 'dark']) {
        const file = path.join(iconDir, `diffstat-${green}${red}-${theme}.svg`);
        if (!written.has(file)) {
            const c = DIFFSTAT[theme];
            const rects = [0, 1, 2, 3, 4].map(i => `<rect x="${(i * 3.35).toFixed(2)}" y="3.5" `
                + `width="2.6" height="9" rx="0.4" fill="${i < green ? c.added : i < colored ? c.deleted : c.none}"/>`);
            fs.mkdirSync(iconDir, { recursive: true });
            fs.writeFileSync(file, '<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16" '
                + `viewBox="0 0 16 16">${rects.join('')}</svg>\n`);
            written.add(file);
        }
        icon[theme] = vscode.Uri.file(file);
    }
    return icon;
}

async function listCommits(root, left, right) {
    if (left.type !== 'commit' || left.ref === EMPTY_TREE) return [];
    const tip = right.type === 'commit' ? right.ref : 'HEAD';
    const out = await git(root, ['log', '--max-count=500',
        '--format=%H%x1f%h%x1f%s%x1f%an, %ar%x1e', `${left.ref}..${tip}`]);
    return out.split('\x1e').map(r => r.trim()).filter(Boolean).map(r => {
        const [hash, short, subject, who] = r.split('\x1f');
        return { hash, short, subject, who };
    });
}

async function makeReview(root, spec) {
    const [files, commits] = await Promise.all([
        listFiles(root, spec.left, spec.right),
        listCommits(root, spec.left, spec.right),
    ]);
    countLines(root, spec.left, spec.right, files);
    return { root, ...spec, files, commits, last: -1 };
}

// git: URIs as Source Control makes them: "" is the index on a diff's right
// side, "~" on its left.
function sideUri(r, rel, side, isLeft) {
    const file = vscode.Uri.file(path.join(r.root, rel));
    if (side.type === 'worktree') return file;
    if (side.type === 'index') return gitApi.toGitUri(file, isLeft ? '~' : '');
    return gitApi.toGitUri(file, side.ref);
}

// A diff's two sides, left and right. git:'s provider fails the whole diff
// on a path its ref lacks ("file not found") but reads the empty tree as an
// empty file, so the empty tree stands in on the side a file is missing
// from: the left of an added or untracked file, the right of a deleted one.
function diffUris(r, f) {
    const empty = () => gitApi.toGitUri(vscode.Uri.file(path.join(r.root, f.path)), EMPTY_TREE);
    return [
        f.status === 'A' || f.status === 'U' ? empty() : sideUri(r, f.oldPath || f.path, r.left, true),
        f.status === 'D' ? empty() : sideUri(r, f.path, r.right, false),
    ];
}

// The first changed line on the right side, 0-based, from the first hunk of
// a zero-context diff: where a diff of this file should open.
async function firstChange(r, f) {
    if (f.status === 'U' || f.status === 'D') return 0;
    const paths = f.oldPath ? [f.oldPath, f.path] : [f.path];
    const out = await git(r.root, [...diffArgs(r.left, r.right), '-U0', '-M', '--', ...paths])
        .catch(() => '');
    const m = out.match(/^@@ -\d+(?:,\d+)? \+(\d+)(?:,\d+)? @@/m);
    return m ? Math.max(Number(m[1]) - 1, 0) : 0;
}

async function openFile(i, preserveFocus) {
    const r = review;
    const f = r.files[i];
    r.last = i;
    const line = await firstChange(r, f);
    const [left, right] = diffUris(r, f);
    await vscode.commands.executeCommand('vscode.diff', left, right,
        `${path.basename(f.path)} (${r.label})`,
        { preview: true, preserveFocus, selection: new vscode.Range(line, 0, line, 0) });
    if (tree?.visible) {
        tree.reveal(r.fileItems[i], { select: true, focus: false }).then(undefined, () => {});
    }
}

// The file the active diff shows, by path, whatever opened it: this, Source
// Control or GitLens.
function currentIndex() {
    const r = review;
    const input = vscode.window.tabGroups.activeTabGroup.activeTab?.input;
    const uris = input instanceof vscode.TabInputTextDiff ? [input.modified, input.original]
        : input instanceof vscode.TabInputText ? [input.uri] : [];
    for (const u of uris) {
        const p = u.fsPath;
        const i = r.files.findIndex(f =>
            [f.path, f.oldPath].some(rel => rel && (p === path.join(r.root, rel) || p.endsWith(`/${rel}`))));
        if (i !== -1) return i;
    }
    return r.last;
}

async function step(delta) {
    if (!review || !review.files.length) {
        vscode.window.showInformationMessage('Nothing under review: start with Review: Choose What to Review.');
        return;
    }
    const cur = currentIndex();
    const i = cur === -1 ? (delta > 0 ? 0 : review.files.length - 1) : cur + delta;
    if (i < 0 || i >= review.files.length) {
        vscode.window.setStatusBarMessage(`Review: ${i < 0 ? 'first' : 'last'} file`, 2000);
        return;
    }
    await openFile(i, false);
}

// Hunks are the diff editor's own: compareEditor.nextChange and
// previousChange step from the modified side's cursor, by the editor's own
// changes, but wrap around at the ends, with no setting to stop them. The
// editor's changes aren't in the extension API (textEditorDiffInformation
// is still a proposal), so Review diffs the two sides itself, only to see
// whether any change lies beyond the cursor, and stops if none does. Lines
// compare as the editor compares them, and an insertion or deletion counts
// only where it lies beyond the cursor wherever the editor slides it. The
// editor's own alignment of lines, weighted by their length, isn't copied,
// so its changes may still differ from these now and then; should it wrap
// all the same, the cursor goes back. Against vscode's own diff, the copy
// monaco-editor ships, on some 3000 changed files with the cursor at each change, these stopped
// short of a change it had twice in 21000 steps, and let it wrap 73 times.
async function stepChange(dir) {
    const command = dir > 0 ? 'workbench.action.compareEditor.nextChange'
        : 'workbench.action.compareEditor.previousChange';
    const group = vscode.window.tabGroups.activeTabGroup;
    const input = group.activeTab?.input;
    const modified = input instanceof vscode.TabInputTextDiff
        && vscode.window.visibleTextEditors.find(e =>
            e.document.uri.toString() === input.modified.toString()
            && (e.viewColumn === undefined || e.viewColumn === group.viewColumn));
    if (!modified) return vscode.commands.executeCommand(command);

    const line = modified.selection.active.line + 1;  // 1-based, as the editor counts
    const count = modified.document.lineCount;
    const trim = vscode.workspace.getConfiguration('diffEditor', input.modified)
        .get('ignoreTrimWhitespace', true);
    // Without the other side, as with a scheme no provider serves, the
    // editor steps alone, and only the cursor's going back stops it.
    const changes = await vscode.workspace.openTextDocument(input.original)
        .then(original => lineChanges(original, modified.document, trim), () => undefined);
    const end = `Review: ${dir > 0 ? 'last' : 'first'} change`;
    if (changes) {
        const more = dir > 0
            ? line < count && changes.some(c => c.lowest + 1 > line)
            : changes.some(c => c.highest + 1 < line);
        if (!more) {
            vscode.window.setStatusBarMessage(end, 2000);
            return;
        }
    }

    const before = modified.selection;
    let moved;
    const seen = new Promise(resolve => {
        const sub = vscode.window.onDidChangeTextEditorSelection(e => {
            if (e.textEditor === modified) { sub.dispose(); resolve(e.selections[0]); }
        });
        setTimeout(() => { sub.dispose(); resolve(undefined); }, 300);
    }).then(s => { moved = s; });
    await vscode.commands.executeCommand(command);
    if (!moved) await seen;
    const after = moved ?? modified.selection;
    if (dir > 0 ? after.active.line < before.active.line : after.active.line > before.active.line) {
        modified.selection = before;
        modified.revealRange(before, vscode.TextEditorRevealType.InCenterIfOutsideViewport);
        vscode.window.setStatusBarMessage(end, 2000);
    }
}

// The changes between two documents' lines, for stepChange: each the
// modified side's lines [start, end), 0-based, with the lowest and highest
// line an insertion or deletion can start at as it slides over lines that
// are the same at both of its ends. Undefined past 2000 edits, as the walk
// back keeps memory quadratic in them; the last result is kept, as the same
// diff is asked about at every step.
let lastChanges;
function lineChanges(a, b, trim) {
    const key = `${a.uri}@${a.version}\n${b.uri}@${b.version}\n${trim}`;
    if (lastChanges?.key === key) return lastChanges.changes;
    const ids = new Map();
    const lines = doc => {
        const out = [];
        for (let i = 0; i < doc.lineCount; i++) {
            const t = doc.lineAt(i).text;
            const k = trim ? t.trim() : t;
            let id = ids.get(k);
            if (id === undefined) ids.set(k, id = ids.size);
            out.push(id);
        }
        return out;
    };
    const A = lines(a), B = lines(b);
    let changes = myers(A, B, 2000);
    if (changes) changes = slide(changes, A, B);
    lastChanges = { key, changes };
    return changes;
}

// Myers' O(ND) diff of two arrays: the runs of edits between equal
// stretches, as { aStart, aEnd, bStart, bEnd }, or undefined past `limit`
// edits.
function myers(a, b, limit) {
    let pre = 0;
    while (pre < a.length && pre < b.length && a[pre] === b[pre]) pre++;
    let n = a.length, m = b.length;
    while (n > pre && m > pre && a[n - 1] === b[m - 1]) { n--; m--; }
    const A = a.slice(pre, n), B = b.slice(pre, m);
    const N = A.length, M = B.length;
    if (N === 0 && M === 0) return [];
    const off = N + M + 1;
    const v = new Int32Array(2 * off + 1);
    const trace = [];  // v before each step d, for k in [-d-1, d+1]
    let D = -1;
    search:
    for (let d = 0; d <= N + M; d++) {
        if (d > limit) return undefined;
        trace.push(v.slice(off - d - 1, off + d + 2));
        for (let k = -d; k <= d; k += 2) {
            let x = k === -d || (k !== d && v[off + k - 1] < v[off + k + 1])
                ? v[off + k + 1] : v[off + k - 1] + 1;
            let y = x - k;
            while (x < N && y < M && A[x] === B[y]) { x++; y++; }
            v[off + k] = x;
            if (x >= N && y >= M) { D = d; break search; }
        }
    }
    // Back from the end, one edit per step, each followed by a run of
    // equal lines that ends the change it belongs to.
    const changes = [];
    let c;
    let x = N, y = M;
    for (let d = D; d > 0; d--) {
        const t = trace[d];
        const at = k => t[k + d + 1];
        const k = x - y;
        const down = k === -d || (k !== d && at(k - 1) < at(k + 1));
        const pk = down ? k + 1 : k - 1;
        const px = at(pk), py = px - pk;
        const sx = down ? px : px + 1, sy = sx - k;
        if (c && x > sx) { changes.push(c); c = undefined; }
        if (!c) c = { aEnd: sx + pre, bEnd: sy + pre };
        c.aStart = px + pre;
        c.bStart = py + pre;
        x = px;
        y = py;
    }
    if (c) changes.push(c);
    return changes.reverse();
}

// Where on the modified side each change can start: an insertion or a
// deletion slides up or down while the line it would take in is the same as
// the one it would give up, and not into a neighbour; a change of both sides
// stays.
function slide(changes, A, B) {
    return changes.map((c, i) => {
        const prev = changes[i - 1], next = changes[i + 1];
        let lowest = c.bStart, highest = c.bStart;
        if (c.aStart === c.aEnd || c.bStart === c.bEnd) {
            const [s, len, lo, hi] = c.aStart === c.aEnd
                ? [B, c.bEnd - c.bStart, prev ? prev.bEnd : 0, next ? next.bStart : B.length]
                : [A, c.aEnd - c.aStart, prev ? prev.aEnd : 0, next ? next.aStart : A.length];
            const start = c.aStart === c.aEnd ? c.bStart : c.aStart;
            for (let p = start; p > lo && s[p - 1] === s[p - 1 + len]; p--) lowest--;
            for (let p = start; p + len < hi && s[p] === s[p + len]; p++) highest++;
        }
        return { ...c, lowest, highest };
    });
}

function show(r, keepHistory) {
    if (review && !keepHistory) history.push(review);
    review = r;
    const groups = [];
    r.commitGroup = { kind: 'group', id: 'commits', title: `Commits (${r.commits.length})` };
    r.fileGroup = { kind: 'group', id: 'files', title: `Files (${r.files.length})` };
    if (r.files.some(f => f.added !== undefined)) r.fileGroup.description = delta(total(r.files));
    r.commitItems = r.commits.map(c => ({ kind: 'commit', c, parent: r.commitGroup }));
    r.fileItems = r.files.map((f, i) => ({ kind: 'file', f, i, parent: r.fileGroup }));
    if (r.commits.length) groups.push({ kind: 'log' }, r.commitGroup);
    groups.push(r.fileGroup);
    r.groups = groups;
    tree.description = r.label;
    vscode.commands.executeCommand('setContext', 'review.canGoBack', history.length > 0);
    vscode.commands.executeCommand('setContext', 'review.gitLensCompare',
        !!vscode.extensions.getExtension('eamodio.gitlens')
        && r.left.type !== 'index' && r.right.type !== 'index' && r.left.ref !== EMPTY_TREE);
    treeChanged.fire();
}

async function start(root, choice) {
    const spec = await choice.run(root);
    if (!spec) return;
    show({ ...(await makeReview(root, spec)), choice });
    // The list comes into view, then the first file opens at its first
    // change, taking the focus, so i/k work at once.
    await vscode.commands.executeCommand('review.changes.focus');
    await showLog(undefined, false);
    if (review.files.length) await openFile(0, false);
}

async function menu() {
    const root = await pickRoot();
    if (!root) return;
    const qp = vscode.window.createQuickPick();
    qp.title = `Review ${path.basename(root)}`;
    qp.placeholder = 'Press a key';
    qp.items = CHOICES.map(c => ({ label: c.key, description: c.title, detail: c.detail, choice: c }));
    const choice = await new Promise(resolve => {
        // One key picks at once; any other keeps the list whole.
        qp.onDidChangeValue(v => {
            const c = CHOICES.find(c => c.key === v);
            if (c) { resolve(c); qp.hide(); } else if (v) qp.value = '';
        });
        qp.onDidAccept(() => { resolve(qp.selectedItems[0]?.choice); qp.hide(); });
        qp.onDidHide(() => resolve(undefined));
        qp.show();
    });
    qp.dispose();
    if (choice) await start(root, choice);
}

async function refresh() {
    if (!review) return;
    const r = review;
    // Typed revisions are kept as typed; the other choices are measured anew,
    // HEAD and the closest ancestor having perhaps moved.
    const spec = r.choice && r.choice.key !== 'r' ? await r.choice.run(r.root) : r;
    if (!spec) return;
    show({ ...(await makeReview(r.root, spec)), choice: r.choice }, true);
}

// A commit in the list narrows the review to it; review.back returns.
async function narrow(arg) {
    const c = arg.c || arg;  // from the view's button, its element; else the commit
    const r = review;
    show(await makeReview(r.root, {
        label: `${c.short} ${c.subject}`,
        left: commit(await parent(r.root, c.hash)),
        right: commit(c.hash),
    }));
    if (review.files.length) await openFile(0, false);
}

// The same range in GitLens's Search & Compare, for its tools: ref1 is the
// newer side there, ref2 the older, and "" the working tree. It has no index,
// so staged and unstaged reviews don't offer it.
async function toGitLens() {
    const r = review;
    if (!r) return;
    const ref = side => side.type === 'worktree' ? '' : side.ref;
    await vscode.commands.executeCommand('gitlens.compareWith',
        { repoPath: r.root, ref1: ref(r.right), ref2: ref(r.left) });
}

function back() {
    const r = history.pop();
    if (r) show(r, true);
}

// Markdown outside code spans goes in as written, but with HTML on for the
// colours, a < there would open a tag, and a # at a line's start a heading.
function messageMarkdown(text) {
    return text.split(/(`[^`\n]*`)/).map((part, i) => i % 2 ? part
        : part.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/^(\s*)#/mg, '$1\\#')).join('');
}

const color = (hex, text) => `<span style="color:${hex};">${text}</span>`;

async function commitTooltip(root, hash) {
    const base = await parent(root, hash);
    const [meta, stat, names] = await Promise.all([
        git(root, ['show', '-s', '--format=%an%x1f%aI%x1f%ar%x1f%h%x1f%B', hash]),
        git(root, ['diff', '--shortstat', base, hash]),
        git(root, ['diff', '--name-status', '-M', base, hash]),
    ]);
    const [author, iso, ago, short, message] = meta.split('\x1f');
    const date = new Date(iso).toLocaleString('en-US', { dateStyle: 'long', timeStyle: 'short' });
    const n = { A: 0, M: 0, D: 0 };
    // Renamed, copied and retyped count as changed, as GitLens counts them.
    for (const line of names.split('\n')) if (line) n[line[0] in n ? line[0] : 'M']++;
    const files = (stat.match(/(\d+) files? changed/) || [, 0])[1];
    const added = Number((stat.match(/(\d+) insertions?/) || [, 0])[1]);
    const deleted = Number((stat.match(/(\d+) deletions?/) || [, 0])[1]);
    const plural = (k, word) => `${k} ${word}${k === 1 ? '' : 's'}`;
    const [subject, ...body] = message.trim().split('\n');

    const md = new vscode.MarkdownString('', true);
    md.supportHtml = true;
    md.appendMarkdown('**').appendText(author).appendMarkdown(`** · $(history) ${ago} (${date})\n\n`);
    md.appendMarkdown(`$(git-commit) \`${short}\` · ${color('#3fb950', `+${n.A}`)} ${color('#d29922', `~${n.M}`)} ${color('#f85149', `-${n.D}`)}`
        + ` (${files} files changed) ${color('#3fb950', plural(added, 'addition'))}, ${color('#f85149', plural(deleted, 'deletion'))}\n\n---\n\n`);
    md.appendMarkdown('**').appendText(subject).appendMarkdown('**\n\n');
    md.appendMarkdown(messageMarkdown(body.join('\n').trim()));
    md.appendMarkdown('\n\n---\n\n*Click to show it in the log; the filter button reviews it alone.*');
    return md;
}

// The log: every commit of the review in full, newest first, as a page of its
// own, a webview. One git log for the files' statuses and one for their line
// counts, with merges diffed against their first parent, as the review does.
async function loadLog(r) {
    if (r.log) return r.log;
    if (!r.commits.length) return (r.log = []);
    const tip = r.right.type === 'commit' ? r.right.ref : 'HEAD';
    const range = `${r.left.ref}..${tip}`;
    const run = extra => git(r.root, ['log', '--max-count=500', '-M',
        '--format=%x1e%H%x1f%h%x1f%an%x1f%aI%x1f%ar%x1f%B%x1d', '--diff-merges=first-parent', extra, range]);
    const [names, nums] = await Promise.all([run('--name-status'), run('--numstat')]);
    const records = out => out.split('\x1e').filter(Boolean).map(rec => {
        const [head, diff = ''] = rec.split('\x1d');
        return { head: head.split('\x1f'), lines: diff.split('\n').filter(Boolean) };
    });
    const counts = new Map(records(nums).map(x => [x.head[0], x.lines.map(l => l.split('\t'))]));
    r.log = records(names).map(({ head, lines }) => {
        const [hash, short, author, iso, ago, message] = head;
        const files = lines.map(l => {
            const t = l.split('\t');
            return t[0][0] === 'R' || t[0][0] === 'C'
                ? { status: t[0][0], oldPath: t[1], path: t[2] } : { status: t[0][0], path: t[1] };
        });
        const c = counts.get(hash) || [];
        if (c.length === files.length) {
            files.forEach((f, i) => { f.added = c[i][0]; f.deleted = c[i][1]; });
        }
        const sum = k => c.reduce((n, x) => n + (Number(x[k]) || 0), 0);
        const [subject, ...body] = message.trim().split('\n');
        return { hash, short, author, iso, ago, subject, body: body.join('\n').trim(), files, added: sum(0), deleted: sum(1) };
    });
    return r.log;
}

const html = s => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');

// All the messages through Cursor's own Markdown renderer at once, split
// again at a marker paragraph; plain text if the renderer is not there.
async function renderBodies(entries) {
    const marker = i => `REVIEW-MARKER-${i}`;
    const source = entries.map((e, i) => `${messageMarkdown(e.body)}\n\n${marker(i)}\n\n`).join('');
    try {
        const out = await vscode.commands.executeCommand('markdown.api.render', source);
        const parts = String(out).split(/<p[^>]*>\s*REVIEW-MARKER-\d+\s*<\/p>\s*/);
        if (parts.length >= entries.length) return parts.slice(0, entries.length);
    } catch { /* below */ }
    return entries.map(e => e.body ? `<pre>${html(e.body)}</pre>` : '');
}

async function logHtml(r, entries, webview, scrollTo) {
    const nonce = [...Array(32)].map(() => Math.random().toString(36)[2]).join('');
    const bodies = await renderBodies(entries);
    const sections = entries.map((e, i) => {
        const n = { A: 0, M: 0, D: 0 };
        for (const f of e.files) n[f.status in n ? f.status : 'M']++;
        const date = new Date(e.iso).toLocaleString('en-US', { dateStyle: 'long', timeStyle: 'short' });
        const plural = (k, w) => `${k} ${w}${k === 1 ? '' : 's'}`;
        const files = e.files.map(f => `<li><span class="st st-${html(f.status)}">${html(f.status)}</span> `
            + `<a data-act="file" data-hash="${e.hash}" data-path="${html(f.path)}" data-old="${html(f.oldPath || '')}" data-status="${html(f.status)}">${html(f.path)}</a>`
            + (f.oldPath ? ` <span class="dim">← ${html(f.oldPath)}</span>` : '')
            + (f.added !== undefined ? ` <span class="add">+${html(f.added)}</span> <span class="del">-${html(f.deleted)}</span>` : '')
            + '</li>').join('');
        return `<section class="commit" id="c-${e.hash}">
<div class="meta"><span class="author">${html(e.author)}</span> · ${html(e.ago)} <span class="dim">(${html(date)})</span></div>
<div class="meta"><a class="sha" data-act="gitlens" data-hash="${e.hash}" title="Show in GitLens">${html(e.short)}</a>
 · <span class="add">+${n.A}</span> <span class="mod">~${n.M}</span> <span class="del">-${n.D}</span>
 (${plural(e.files.length, 'file')} changed) <span class="add">${plural(e.added, 'addition')}</span>, <span class="del">${plural(e.deleted, 'deletion')}</span>
 · <a data-act="narrow" data-hash="${e.hash}">review this commit alone</a></div>
<h2>${html(e.subject)}</h2>
<div class="body">${bodies[i]}</div>
<ul class="files">${files}</ul>
</section>`;
    }).join('\n');
    return `<!DOCTYPE html><html><head><meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; style-src 'unsafe-inline'; img-src ${webview.cspSource} https: data:; script-src 'nonce-${nonce}';">
<style>
body { font-family: var(--vscode-font-family); font-size: var(--vscode-font-size); color: var(--vscode-foreground); padding: 0 1.5em 3em; max-width: 60em; }
.commit { border-bottom: 1px solid var(--vscode-panel-border); padding: 1em 0; }
.commit.hl { background: var(--vscode-editor-findMatchHighlightBackground); }
.meta { margin: .2em 0; }
.author { font-weight: bold; }
.dim { opacity: .7; }
h2 { font-size: 1.15em; margin: .8em 0 .4em; }
a { color: var(--vscode-textLink-foreground); cursor: pointer; text-decoration: none; }
a:hover { text-decoration: underline; }
.sha, code, pre { font-family: var(--vscode-editor-font-family); }
code { background: var(--vscode-textCodeBlock-background); padding: 0 .2em; border-radius: 3px; }
pre { white-space: pre-wrap; }
.add { color: var(--vscode-gitDecoration-addedResourceForeground); }
.mod { color: var(--vscode-gitDecoration-modifiedResourceForeground); }
.del { color: var(--vscode-gitDecoration-deletedResourceForeground); }
.files { list-style: none; padding-left: 0; margin: .6em 0 0; font-family: var(--vscode-editor-font-family); }
.st { display: inline-block; width: 1.2em; opacity: .8; }
</style></head>
<body data-scroll="${html(scrollTo || '')}">
<p class="dim">${html(r.label)}: ${plural0(entries.length, 'commit')}, newest first. A file opens its diff in that commit; the hash opens GitLens.</p>
${sections}
<script nonce="${nonce}">
const api = acquireVsCodeApi();
document.addEventListener('click', e => {
    const a = e.target.closest && e.target.closest('a');
    if (!a) return;
    e.preventDefault();
    if (a.dataset.act) api.postMessage({ type: a.dataset.act, hash: a.dataset.hash, path: a.dataset.path, old: a.dataset.old, status: a.dataset.status });
    else if (a.getAttribute('href')) api.postMessage({ type: 'link', href: a.getAttribute('href') });
});
function scrollTo(hash) {
    const el = document.getElementById('c-' + hash);
    if (!el) return;
    el.scrollIntoView({ block: 'start' });
    el.classList.add('hl');
    setTimeout(() => el.classList.remove('hl'), 1500);
}
window.addEventListener('message', e => { if (e.data && e.data.type === 'scroll') scrollTo(e.data.hash); });
if (document.body.dataset.scroll) scrollTo(document.body.dataset.scroll);
</script></body></html>`;
}

function plural0(k, w) {
    return `${k} ${w}${k === 1 ? '' : 's'}`;
}

let logPanel;        // the log's webview, one for all reviews
let logReview;       // the review it shows

// Opens the log, with the focus or behind the active editor, scrolled to a
// commit if given; drawn again only when the review is another.
async function showLog(hash, focus) {
    const r = review;
    if (!r || !r.commits.length) return;
    const entries = await loadLog(r);
    const fresh = !logPanel;
    if (fresh) {
        logPanel = vscode.window.createWebviewPanel('review.log', 'Log',
            { viewColumn: vscode.ViewColumn.Active, preserveFocus: !focus },
            { enableScripts: true, retainContextWhenHidden: true, enableFindWidget: true });
        logPanel.onDidDispose(() => { logPanel = undefined; logReview = undefined; });
        logPanel.webview.onDidReceiveMessage(m => guarded(onLogMessage, m));
    }
    logPanel.title = `Log: ${r.label}`;
    if (logReview !== r) {
        logReview = r;
        logPanel.webview.html = await logHtml(r, entries, logPanel.webview, hash);
    } else if (hash) {
        logPanel.webview.postMessage({ type: 'scroll', hash });
    }
    if (!fresh) logPanel.reveal(undefined, !focus);
}

// A file of one commit, from the log: its diff in that commit alone.
async function openCommitFile(root, hash, f) {
    const left = commit(await parent(root, hash));
    const r = { root, left, right: commit(hash) };
    const line = await firstChange(r, f);
    await vscode.commands.executeCommand('vscode.diff', ...diffUris(r, f),
        `${path.basename(f.path)} (${hash.slice(0, 8)})`,
        { preview: true, selection: new vscode.Range(line, 0, line, 0) });
}

async function onLogMessage(m) {
    const r = logReview;
    if (!r) return;
    if (m.type === 'narrow') {
        const c = r.commits.find(c => c.hash === m.hash);
        if (c) await narrow(c);
    } else if (m.type === 'gitlens') {
        await vscode.commands.executeCommand('gitlens.showQuickCommitDetails', { repoPath: r.root, sha: m.hash });
    } else if (m.type === 'file') {
        await openCommitFile(r.root, m.hash, { path: m.path, oldPath: m.old || undefined, status: m.status });
    } else if (m.type === 'link' && /^https?:\/\//.test(m.href)) {
        await vscode.env.openExternal(vscode.Uri.parse(m.href));
    }
}

const STATUS = { M: 'modified', A: 'added', D: 'deleted', R: 'renamed', C: 'copied', T: 'type changed', U: 'untracked' };

const provider = {
    onDidChangeTreeData: treeChanged.event,
    getChildren(el) {
        if (!review) return [];
        if (!el) return review.groups;
        if (el.id === 'commits') return review.commitItems;
        if (el.id === 'files') return review.fileItems;
        return [];
    },
    getParent(el) {
        return el.parent;
    },
    // A commit's hover, filled in only when shown: what GitLens's shows.
    async resolveTreeItem(item, el) {
        if (el.kind === 'commit' && !item.tooltip) {
            item.tooltip = await commitTooltip(review.root, el.c.hash).catch(e => e.message);
        }
        return item;
    },
    getTreeItem(el) {
        if (el.kind === 'group') {
            const item = new vscode.TreeItem(el.title, vscode.TreeItemCollapsibleState.Expanded);
            item.id = `${review.label}:${el.id}`;
            item.description = el.description;
            return item;
        }
        if (el.kind === 'log') {
            const item = new vscode.TreeItem('Log');
            item.description = 'every commit in full';
            item.iconPath = new vscode.ThemeIcon('history');
            item.command = { command: 'review.log', title: 'Show Log' };
            return item;
        }
        if (el.kind === 'commit') {
            const item = new vscode.TreeItem(el.c.subject);
            item.description = `${el.c.short} · ${el.c.who}`;
            item.iconPath = new vscode.ThemeIcon('git-commit');
            item.contextValue = 'commit';
            item.command = { command: 'review.showCommit', title: 'Show in Log', arguments: [el.c.hash] };
            return item;
        }
        const f = el.f;
        const item = new vscode.TreeItem(f.path);
        item.resourceUri = vscode.Uri.file(path.join(review.root, f.path));
        if (f.added !== undefined) {
            try {
                item.iconPath = diffstatIcon(f);
            } catch {
                // the file-type icon, then
            }
        }
        item.description = [f.oldPath ? `${f.status} ← ${f.oldPath}` : f.status, delta(f)]
            .filter(Boolean).join('  ');
        const lines = f.binary ? ', binary' : f.added === undefined ? ''
            : `, ${plural0(f.added, 'line')} added, ${f.deleted} deleted`;
        item.tooltip = `${f.path}: ${STATUS[f.status] || f.status}${f.oldPath ? `, from ${f.oldPath}` : ''}${lines}`;
        item.command = { command: 'review.open', title: 'Open Diff', arguments: [el.i] };
        return item;
    },
};

async function guarded(fn, ...args) {
    try {
        await api();
        return await fn(...args);
    } catch (e) {
        vscode.window.showErrorMessage(`Review: ${e.message}`);
    }
}

function activate(context) {
    iconDir = context.globalStorageUri.fsPath;
    tree = vscode.window.createTreeView('review.changes', { treeDataProvider: provider, showCollapseAll: true });
    context.subscriptions.push(
        tree,
        vscode.commands.registerCommand('review.menu', () => guarded(menu)),
        vscode.commands.registerCommand('review.nextFile', () => guarded(step, 1)),
        vscode.commands.registerCommand('review.previousFile', () => guarded(step, -1)),
        vscode.commands.registerCommand('review.nextChange', () => guarded(stepChange, 1)),
        vscode.commands.registerCommand('review.previousChange', () => guarded(stepChange, -1)),
        vscode.commands.registerCommand('review.refresh', () => guarded(refresh)),
        vscode.commands.registerCommand('review.back', () => guarded(back)),
        vscode.commands.registerCommand('review.toGitLens', () => guarded(toGitLens)),
        vscode.commands.registerCommand('review.open', i => guarded(openFile, i, false)),
        vscode.commands.registerCommand('review.narrow', c => guarded(narrow, c)),
        vscode.commands.registerCommand('review.log', () => guarded(showLog, undefined, true)),
        vscode.commands.registerCommand('review.showCommit', hash => guarded(showLog, hash, true)),
    );
}

module.exports = { activate, deactivate() {} };
