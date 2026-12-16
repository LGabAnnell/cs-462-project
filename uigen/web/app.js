const source = document.getElementById('source');
const sourceHighlight = document.getElementById('source-highlight');
const sourceLines = document.getElementById('source-lines');
const sourceErrors = document.getElementById('source-errors');
let errorLines = new Set();
let lastStartedSource = null;
const tokenKinds = new Map();
for (const [kind, words] of Object.entries({
  keyword: 'let event render in fn if then else',
  type: 'Int Bool String UI Unit List Behaviour Event',
  boolean: 'true false',
  builtin: 'show text column row dyn button map mapE filterE hold map2 mergeWith fold snapshot'
})) {
  for (const word of words.split(' ')) tokenKinds.set(word, kind);
}

function syncSourceScroll() {
  // Match the textarea's content viewport, excluding its scrollbars.
  sourceHighlight.style.width = `${source.clientWidth}px`;
  sourceHighlight.style.height = `${source.clientHeight}px`;
  sourceHighlight.scrollTop = source.scrollTop;
  sourceHighlight.scrollLeft = source.scrollLeft;
  sourceLines.scrollTop = source.scrollTop;
  sourceErrors.scrollTop = source.scrollTop;
}

function updateSourceDisplay() {
  const text = source.value;
  const tokens = /"(?:\\[\s\S]|[^"\\])*"?|[a-zA-Z0-9]+|->|==|[=+*<^:-]/g;
  const fragment = document.createDocumentFragment();
  let end = 0;
  for (const match of text.matchAll(tokens)) {
    fragment.append(document.createTextNode(text.slice(end, match.index)));
    const token = match[0];
    const kind = token[0] === '"' ? 'string'
      : tokenKinds.get(token) || (/^[0-9]+$/.test(token) ? 'number'
        : /^(?:->|==|[=+*<^:-])$/.test(token) ? 'operator' : null);
    if (kind) {
      const span = document.createElement('span');
      span.className = `syntax-${kind}`;
      span.textContent = token;
      fragment.append(span);
    } else {
      fragment.append(document.createTextNode(token));
    }
    end = match.index + token.length;
  }
  // A trailing space preserves the height of an empty final line in <pre>.
  fragment.append(document.createTextNode(text.slice(end) + ' '));
  sourceHighlight.replaceChildren(fragment);
  const lineNumbers = document.createDocumentFragment();
  const errorBackgrounds = document.createDocumentFragment();
  const lineCount = text.split('\n').length;
  for (let line = 1; line <= lineCount; line++) {
    const number = document.createElement('div');
    number.textContent = line;
    const background = document.createElement('div');
    if (errorLines.has(line)) {
      number.className = 'error-line';
      background.className = 'error-line';
    }
    lineNumbers.append(number);
    errorBackgrounds.append(background);
  }
  sourceLines.replaceChildren(lineNumbers);
  sourceErrors.replaceChildren(errorBackgrounds);
  syncSourceScroll();
}

function setSource(value) {
  source.value = value;
  errorLines.clear();
  updateSourceDisplay();
}

source.addEventListener('input', () => {
  errorLines.clear();
  updateSourceDisplay();
});
source.addEventListener('scroll', syncSourceScroll);
new ResizeObserver(syncSourceScroll).observe(source);
updateSourceDisplay();
source.closest('.editor').classList.add('enhanced');
const preview = document.getElementById('preview');
const error = document.getElementById('error');
const events = document.getElementById('events');
let previousFrame = null;
function display(result) {
  if (result.startsWith('ERROR: ')) {
    error.textContent = result.slice(7);
    errorLines.clear();
    if (source.value === lastStartedSource) {
      for (const match of error.textContent.matchAll(/^(\d+):\d+: /gm)) {
        errorLines.add(Number(match[1]));
      }
    }
    updateSourceDisplay();
    return false;
  }
  error.textContent = '';
  errorLines.clear();
  updateSourceDisplay();
  if (previousFrame === result) return true;
  const focused = document.activeElement;
  const buttons = [...preview.querySelectorAll('button[data-on]')];
  const name = focused && focused.dataset ? focused.dataset.on : undefined;
  const index = buttons.filter(button => button.dataset.on === name).indexOf(focused);
  preview.innerHTML = result;
  previousFrame = result;
  if (index >= 0) {
    const replacement = [...preview.querySelectorAll('button[data-on]')]
      .filter(button => button.dataset.on === name)[index];
    if (replacement) replacement.focus();
  }
  return true;
}
let graphCards = new Map();
function updateGraph(graph) {
  document.getElementById('graph-tick').textContent = `Tick ${graph.tick}`;
  for (const node of graph.nodes) {
    const card = graphCards.get(node.id);
    card.element.classList.toggle('active', node.active);
    card.value.textContent = node.contents;
    card.status.textContent = node.active ? 'Event occurred' : '';
  }
}
function renderGraph() {
  const graph = window.uigen.graph();
  const area = document.getElementById('graph-area');
  area.replaceChildren();
  graphCards = new Map();
  if (!graph.nodes.length) {
    area.style.width = '';
    area.style.height = '';
    area.textContent = 'No reactive nodes';
    updateGraph(graph);
    return;
  }
  const positions = new Map();
  const rows = new Map();
  for (const node of graph.nodes) {
    const depth = node.parents.length ? Math.max(...node.parents.map(id => positions.get(id).depth)) + 1 : 0;
    const row = rows.get(depth) || 0;
    rows.set(depth, row + 1);
    positions.set(node.id, { depth, row });
  }
  const skipEdges = graph.nodes.reduce((sum, node) => sum + node.parents.filter(
    id => positions.get(node.id).depth - positions.get(id).depth > 1).length, 0);
  const top = 20 + skipEdges * 8;
  for (const position of positions.values()) {
    position.x = 20 + position.depth * 250;
    position.y = top + position.row * 200;
  }
  const width = 40 + (Math.max(...rows.keys()) + 1) * 250;
  const height = top + Math.max(...rows.values()) * 200;
  area.style.width = `${width}px`;
  area.style.height = `${height}px`;
  const canvas = document.createElement('canvas');
  canvas.width = width;
  canvas.height = height;
  canvas.setAttribute('aria-hidden', 'true');
  area.append(canvas);
  const ctx = canvas.getContext('2d');
  if (ctx) {
    ctx.strokeStyle = '#7a8696';
    ctx.fillStyle = '#7a8696';
    let edge = 0;
    for (const node of graph.nodes) {
      const target = positions.get(node.id);
      for (const parent of node.parents) {
        const origin = positions.get(parent);
        const x1 = origin.x + 190, y1 = origin.y + 75;
        const x2 = target.x, y2 = target.y + 75;
        ctx.beginPath();
        ctx.moveTo(x1, y1);
        if (target.depth - origin.depth === 1) {
          ctx.bezierCurveTo(x1 + 30, y1, x2 - 30, y2, x2, y2);
        } else {
          const gutter = 10 + edge++ * 8;
          ctx.lineTo(x1 + 20, y1);
          ctx.lineTo(x1 + 20, gutter);
          ctx.lineTo(x2 - 20, gutter);
          ctx.lineTo(x2 - 20, y2);
          ctx.lineTo(x2, y2);
        }
        ctx.stroke();
        ctx.beginPath();
        ctx.moveTo(x2, y2);
        ctx.lineTo(x2 - 8, y2 - 5);
        ctx.lineTo(x2 - 8, y2 + 5);
        ctx.closePath();
        ctx.fill();
      }
    }
  }
  for (const node of graph.nodes) {
    const position = positions.get(node.id);
    const card = document.createElement('div');
    card.className = 'graph-node';
    card.style.left = `${position.x}px`;
    card.style.top = `${position.y}px`;
    const title = document.createElement('strong');
    title.textContent = `${node.label} (#${node.id})`;
    const parents = document.createElement('span');
    parents.textContent = node.parents.length ? `Inputs: ${node.parents.map(id => `#${id}`).join(', ')}` : 'No inputs';
    const value = document.createElement('span');
    const status = document.createElement('span');
    status.className = 'status';
    card.append(title, parents);
    if (node.callback !== null) {
      const callback = document.createElement('span');
      const expression = document.createElement('code');
      expression.textContent = node.callback;
      callback.append('Function: ', expression);
      card.append(callback);
    }
    card.append(value, status);
    area.append(card);
    graphCards.set(node.id, { element: card, value, status });
  }
  updateGraph(graph);
}
function dispatch(name, value = '') {
  if (display(window.uigen.dispatch(name, value))) updateGraph(window.uigen.graph());
}
preview.addEventListener('click', event => {
  const button = event.target.closest('button[data-on]');
  if (button && preview.contains(button)) dispatch(button.dataset.on);
});
document.getElementById('run').addEventListener('click', () => {
  if (!window.uigen) { error.textContent = 'The WebAssembly runtime has not loaded.'; return; }
  lastStartedSource = source.value;
  if (!display(window.uigen.start(source.value))) return;
  renderGraph();
  events.replaceChildren();
  for (const item of window.uigen.sources()) {
    if (item.type === 'Unit') {
      const button = document.createElement('button');
      button.textContent = item.name;
      button.addEventListener('click', () => dispatch(item.name));
      events.append(button);
      continue;
    }
    const form = document.createElement('form');
    form.className = 'event';
    const label = document.createElement('label');
    label.textContent = `${item.name} (${item.type})`;
    const input = document.createElement(item.type === 'Bool' ? 'select' : 'input');
    if (item.type === 'Bool') {
      for (const value of ['true', 'false']) input.add(new Option(value, value));
    } else {
      input.type = 'text';
      if (item.type === 'Int') input.inputMode = 'numeric';
    }
    label.append(' ', input);
    const button = document.createElement('button');
    button.textContent = 'Send';
    form.append(label, button);
    form.addEventListener('submit', event => { event.preventDefault(); dispatch(item.name, input.value); });
    events.append(form);
  }
});
document.getElementById('file').addEventListener('change', async event => {
  const file = event.target.files[0];
  if (!file) return;
  try {
    setSource(await file.text());
    document.getElementById('run').click();
  } catch (reason) {
    error.textContent = `Could not read file: ${reason.message}`;
  }
});

let pendingExample = false;
for (const button of document.querySelectorAll('button[data-example]')) {
  button.addEventListener('click', () => {
    setSource(document.getElementById(button.dataset.example).value);
    if (window.uigen) {
      document.getElementById('run').click();
    } else {
      pendingExample = true;
    }
  });
}

window.uigenReady = () => {
  if (!source.value) {
    setSource(document.getElementById('example-counter').value);
    document.getElementById('run').click();
  } else if (pendingExample) {
    document.getElementById('run').click();
  }
};
