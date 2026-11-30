// srcts/icon/markup.ts
var SIZE = 14;
var STROKE_WIDTH = 1.875;
var VIEW_BOX = "0 0 24 24";
function iconMarkup(icon, size = SIZE) {
  const svg = attributeList({
    width: size,
    height: size,
    viewBox: VIEW_BOX,
    fill: "none",
    stroke: "currentColor",
    "stroke-width": STROKE_WIDTH,
    "stroke-linecap": "round",
    "stroke-linejoin": "round",
    "aria-hidden": "true"
  });
  return `<svg${svg}>${icon.map(([tag, attributes]) => `<${tag}${attributeList(attributes)}/>`).join("")}</svg>`;
}
function attributeList(attributes) {
  return Object.entries(attributes).flatMap(([name, value]) => value === void 0 ? [] : [` ${name}="${escaped(String(value))}"`]).join("");
}
function escaped(value) {
  return value.replace(/[&<>"']/g, (char) => `&#${String(char.charCodeAt(0))};`);
}
export {
  SIZE,
  STROKE_WIDTH,
  VIEW_BOX,
  iconMarkup
};
