import fs from "node:fs"

function transformColour(triColour) {
  const pointR = {
    x: 0,
    y: 0.57735
  };
  const pointG = {
    x: 0.5,
    y: -0.288675
  };
  const pointB = {
    x: -0.5,
    y: -0.288675
  };
  const pointC = {
    x: 0,
    y: 0
  };
  const distR = Math.sqrt(Math.pow(triColour.x - pointR.x, 2) + Math.pow(triColour.y - pointR.y, 2));
  const distG = Math.sqrt(Math.pow(triColour.x - pointG.x, 2) + Math.pow(triColour.y - pointG.y, 2));
  const distB = Math.sqrt(Math.pow(triColour.x - pointB.x, 2) + Math.pow(triColour.y - pointB.y, 2));
  const distC = Math.sqrt(Math.pow(triColour.x - pointC.x, 2) + Math.pow(triColour.y - pointC.y, 2));
  const centreScale = 2.366024 - 1.366024 * (distC / 0.57735);
  const clamp = (x, min, max) => {
    return Math.min(Math.max(x, min), max);
  };
  return {
    r: clamp((1 - distR) * centreScale, 0, 1),
    g: clamp((1 - distG) * centreScale, 0, 1),
    b: clamp((1 - distB) * centreScale, 0, 1),
    a: 1
  };
}

function main() {
  const inputFile = process.argv[2];
  const contents = fs.readFileSync(inputFile, "utf8");
  const vec2colour = JSON.parse(contents);
  const vec4colour = transformColour(vec2colour);
  console.log(`r: ${vec4colour.r} g: ${vec4colour.g} b: ${vec4colour.b}`);
}

main();

