// Saving the drawing in a container as a file: the SVG as it stands, with
// the stylesheet's rules for its marks written into it so it stands alone,
// or that SVG drawn onto a canvas at `scale` and saved as a PNG.
const standalone = (selector, css) => {
  const svg = document.querySelector(selector + " svg");
  if (!svg) return null;
  const copy = svg.cloneNode(true);
  const [, , width, height] = (svg.getAttribute("viewBox") || "0 0 960 720").split(/\s+/).map(Number);
  copy.setAttribute("xmlns", "http://www.w3.org/2000/svg");
  copy.setAttribute("width", width);
  copy.setAttribute("height", height);
  const style = document.createElementNS("http://www.w3.org/2000/svg", "style");
  style.textContent = css;
  copy.insertBefore(style, copy.firstChild);
  return { text: new XMLSerializer().serializeToString(copy), width, height };
};

const download = (blob, filename) => {
  const url = URL.createObjectURL(blob);
  const link = document.createElement("a");
  link.href = url;
  link.download = filename;
  document.body.appendChild(link);
  link.click();
  link.remove();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
};

export const saveSvgImpl = (selector) => (css) => (filename) => () => {
  const drawn = standalone(selector, css);
  if (drawn) download(new Blob([drawn.text], { type: "image/svg+xml" }), filename);
};

export const savePngImpl = (selector) => (css) => (scale) => (background) => (filename) => () => {
  const drawn = standalone(selector, css);
  if (!drawn) return;
  const image = new Image();
  image.onload = () => {
    const canvas = document.createElement("canvas");
    canvas.width = drawn.width * scale;
    canvas.height = drawn.height * scale;
    const context = canvas.getContext("2d");
    context.fillStyle = background;
    context.fillRect(0, 0, canvas.width, canvas.height);
    context.drawImage(image, 0, 0, canvas.width, canvas.height);
    canvas.toBlob((blob) => download(blob, filename), "image/png");
  };
  image.src = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(drawn.text);
};
