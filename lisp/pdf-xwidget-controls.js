// This script runs in all frames, but installs controls only in WebKit's PDF UI.
(async () => {
  if (location.protocol !== 'webkit-pdfjs-viewer:' || window.__emacsPDFControls) return;
  if (document.readyState === 'loading')
    await new Promise(resolve => document.addEventListener('DOMContentLoaded', resolve, {once: true}));
  const viewer = document.getElementById('viewerContainer');
  if (!viewer) return;
  window.__emacsPDFControls = true;
  const page = direction => viewer.scrollBy(0, direction * viewer.clientHeight * 0.9);
  window.addEventListener('message', event => {
    if (event.source !== parent) return;
    if (event.data?.type === 'emacs-pdf-scroll') page(event.data.direction);
    if (event.data?.type === 'emacs-pdf-pan') viewer.scrollBy(event.data.x, event.data.y);
  });
  const arrows = {ArrowDown: [0, 40], ArrowUp: [0, -40], ArrowRight: [40, 0], ArrowLeft: [-40, 0]};
  document.addEventListener('keydown', event => {
    if (event.ctrlKey || event.altKey || event.metaKey || event.shiftKey ||
        event.target.closest('input, textarea, select, [contenteditable="true"]')) return;
    if (event.key === 'PageDown' || event.key === 'PageUp') {
      page(event.key === 'PageDown' ? 1 : -1);
    } else if (arrows[event.key]) {
      viewer.scrollBy(...arrows[event.key]);
    } else return;
    event.preventDefault();
    event.stopPropagation();
  }, true);

  let state = null, frame = null, marker = null, suppressMouseDown = false;
  function stop() {
    state = null;
    if (frame !== null) cancelAnimationFrame(frame);
    frame = null;
    marker?.remove();
    marker = null;
  }
  function tick(time) {
    if (!state) return;
    if (state.time) {
      const elapsed = Math.min(time - state.time, 100) / 1000;
      viewer.scrollBy(state.vx * elapsed, state.vy * elapsed);
    }
    state.time = time;
    frame = requestAnimationFrame(tick);
  }
  document.addEventListener('pointerdown', event => {
    if (state) {
      stop();
      suppressMouseDown = true;
    } else if (event.button === 1 && viewer.contains(event.target)) {
      state = {x: event.clientX, y: event.clientY, vx: 0, vy: 0, time: 0};
      marker = document.createElement('div');
      marker.dataset.emacsPdfAutoscroll = 'true';
      marker.style.cssText = `position:fixed;z-index:2147483647;left:${state.x - 11}px;top:${state.y - 11}px;width:20px;height:20px;border:2px solid #555;border-radius:50%;box-shadow:0 0 0 1px white;pointer-events:none`;
      document.body.appendChild(marker);
      frame = requestAnimationFrame(tick);
    } else return;
    event.preventDefault();
    event.stopPropagation();
  }, true);
  document.addEventListener('mousedown', event => {
    if (suppressMouseDown || event.button === 1) {
      suppressMouseDown = false;
      event.preventDefault();
      event.stopPropagation();
    }
  }, true);
  document.addEventListener('auxclick', event => {
    if (event.button === 1) event.preventDefault();
  }, true);
  document.addEventListener('pointermove', event => {
    if (!state) return;
    const speed = delta => Math.abs(delta) > 12
      ? Math.sign(delta) * Math.min(1400, (Math.abs(delta) - 12) * 10) : 0;
    state.vx = speed(event.clientX - state.x);
    state.vy = speed(event.clientY - state.y);
  }, true);
  document.addEventListener('keydown', stop, true);
  document.addEventListener('wheel', stop, true);
  window.addEventListener('blur', stop);
  window.addEventListener('pagehide', stop);
})();
