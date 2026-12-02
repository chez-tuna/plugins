import { send, define } from "tuna";

const fingers = new Map();

function board() {
  return document.getElementById("keyboard");
}

function keyAt(x, y) {
  const b = board();
  if (b === null) return null;
  const hit = document.elementFromPoint(x, y)?.closest(".keyboard-key, .keyboard-handle");
  if (hit && b.contains(hit)) return hit;
  let best = null;
  let bestDistance = Infinity;
  for (const key of b.querySelectorAll(".keyboard-key, .keyboard-handle")) {
    const r = key.getBoundingClientRect();
    if (r.width === 0 || r.height === 0) continue;
    const dx = Math.max(r.left - x, 0, x - r.right);
    const dy = Math.max(r.top - y, 0, y - r.bottom);
    const distance = dx * dx + dy * dy;
    if (distance < bestDistance) {
      best = key;
      bestDistance = distance;
    }
  }
  return best;
}

function place(key, x, y) {
  const r = key.getBoundingClientRect();
  return { key: key.id, x: (x - r.left) / r.width, y: (y - r.top) / r.height };
}

function light(key) {
  key.setAttribute("data-pressed", "");
}

// Two fingers may rest on one key.
function unlight(key) {
  for (const f of fingers.values()) if (f.key.id === key.id) return;
  key.removeAttribute("data-pressed");
  document.getElementById(key.id)?.removeAttribute("data-pressed");
}

function tick() {
  if (typeof navigator.playHaptics === "function") navigator.playHaptics("tick");
  else if (typeof navigator.vibrate === "function") navigator.vibrate(10);
}

// One move item per finger is in flight, carrying every point since the
// last, so a moving finger costs Tuna one batch a round trip.
function sendMoves(finger) {
  if (finger.moving || finger.points.length === 0) return;
  const points = finger.points;
  finger.points = [];
  finger.moving = true;
  send({ type: "keyboard", action: "move", finger: finger.id, points }).then(() => {
    finger.moving = false;
    if (fingers.get(finger.id) === finger) sendMoves(finger);
  });
}

// Tuna counts a held key's repeats from these reports' times, so a slow
// network makes repeats late, never extra.
function reportHold(finger) {
  if (fingers.get(finger.id) !== finger) return;
  if (!finger.holding && finger.key.isConnected && finger.key.hasAttribute("data-keyboard-repeats")) {
    finger.holding = true;
    send({ type: "keyboard", action: "hold", finger: finger.id, t: performance.now() }).then(() => {
      finger.holding = false;
    });
  }
  requestAnimationFrame(() => reportHold(finger));
}

document.addEventListener("pointerdown", (event) => {
  const b = board();
  if (b === null || !(event.target instanceof Element) || !b.contains(event.target)) return;
  // A touch on the keys never scrolls, selects, focuses or makes the
  // mouse events the views plugin would take for a click.
  event.preventDefault();
  const key = keyAt(event.clientX, event.clientY);
  if (key === null) return;
  const old = fingers.get(event.pointerId);
  if (old) unlight(old.key);
  const finger = { id: event.pointerId, key, downKey: key.id, points: [], moving: false, holding: false };
  fingers.set(event.pointerId, finger);
  light(key);
  if (b.hasAttribute("data-haptics")) tick();
  send({ type: "keyboard", action: "down", finger: event.pointerId, ...place(key, event.clientX, event.clientY),
         t: event.timeStamp });
  requestAnimationFrame(() => reportHold(finger));
}, true);

document.addEventListener("pointermove", (event) => {
  const finger = fingers.get(event.pointerId);
  if (finger === undefined) return;
  const coalesced = typeof event.getCoalescedEvents === "function" ? event.getCoalescedEvents() : [];
  for (const e of coalesced.length > 0 ? coalesced : [event]) {
    const key = keyAt(e.clientX, e.clientY);
    if (key === null) continue;
    const p = place(key, e.clientX, e.clientY);
    finger.points.push([p.key, p.x, p.y, e.timeStamp]);
    if (key.id !== finger.key.id) {
      const left = finger.key;
      finger.key = key;
      unlight(left);
      light(key);
    } else if (key !== finger.key) {
      finger.key = key;
    }
  }
  sendMoves(finger);
}, true);

// A tap's click comes after its pointer events; only a click with none
// before it, as assistive technology makes, is a press of its own.
let lastUp = null;

function released(event) {
  const finger = fingers.get(event.pointerId);
  if (finger === undefined) return;
  fingers.delete(event.pointerId);
  unlight(finger.key);
  if (finger.points.length > 0) {
    send({ type: "keyboard", action: "move", finger: finger.id, points: finger.points });
    finger.points = [];
  }
  if (event.type === "pointercancel") {
    send({ type: "keyboard", action: "cancel", finger: finger.id, t: event.timeStamp });
    return;
  }
  const key = keyAt(event.clientX, event.clientY) ?? finger.key;
  const item = { type: "keyboard", action: "up", finger: finger.id, ...place(key, event.clientX, event.clientY),
                 t: event.timeStamp };
  if (key.id === finger.downKey && key.hasAttribute("data-keyboard-quit")) item.quit = true;
  lastUp = { key: key.id, t: event.timeStamp };
  send(item);
}

document.addEventListener("pointerup", released, true);
document.addEventListener("pointercancel", released, true);

document.addEventListener("click", (event) => {
  const b = board();
  const key = event.target instanceof Element ? event.target.closest(".keyboard-key, .keyboard-handle") : null;
  if (b === null || key === null || !b.contains(key)) return;
  event.preventDefault();
  if (lastUp !== null && lastUp.key === key.id && event.timeStamp - lastUp.t < 1000) {
    lastUp = null;
    return;
  }
  send({ type: "keyboard", action: "press", key: key.id });
}, true);

// Tuna keeps no identity for a device, so the device keeps its own
// choice, as a browser keeps its settings.
const choiceKey = "tuna-keyboard";

function chosen() {
  try {
    const v = localStorage.getItem(choiceKey);
    return v === null ? null : v === "on";
  } catch {
    return null;
  }
}

define("keyboard-choose", (on) => {
  try {
    localStorage.setItem(choiceKey, on ? "on" : "off");
  } catch {
    // A page that may not store keeps the choice until it reloads.
  }
});

const coarse = matchMedia("(pointer: coarse)");
const fine = matchMedia("(any-pointer: fine)");

function reportDevice() {
  send({ type: "keyboard", action: "device", coarse: coarse.matches, fine: fine.matches, chosen: chosen() });
}

coarse.addEventListener("change", reportDevice);
fine.addEventListener("change", reportDevice);
reportDevice();
