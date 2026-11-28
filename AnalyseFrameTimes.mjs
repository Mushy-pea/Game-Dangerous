import fs from "node:fs"

function findAverage(frameTimes, min, max) {
  let total = 0;
  for (let n = min; n <= max; n = n + 2) {
    total = total + frameTimes[n];
  }
  return (total / ((frameTimes.length - 2) / 2));
}

function findLongest(frameTimes, min, max) {
  let longest = 0;
  for (let n = min; n <= max; n = n + 2) {
    if (frameTimes[n] > longest) {
      longest = frameTimes[n];
    }
  }
  return longest;
}

function findShortest(frameTimes, min, max) {
  let shortest = 1000000000;
  for (let n = min; n <= max; n = n + 2) {
    if (frameTimes[n] < shortest) {
      shortest = frameTimes[n];
    }
  }
  return shortest;
}

function main() {
  const inputFile = process.argv[2];
  const contents = fs.readFileSync(inputFile, "utf8");
  const frameTimes = JSON.parse(contents);
  const max0 = frameTimes.length - 2;
  const max1 = frameTimes.length -1;
  const averageLogic = findAverage(frameTimes, 2, max0);
  const averageRender = findAverage(frameTimes, 3, max1);
  const minLogic = findShortest(frameTimes, 2, max0);
  const minRender = findShortest(frameTimes, 3, max1);
  const maxLogic = findLongest(frameTimes, 2, max0);
  const maxRender = findLongest(frameTimes, 3, max1);

  console.log(`Average game logic frame time: ${averageLogic} nanoseconds`);
  console.log(`Average rendering frame time: ${averageRender} nanoseconds`);
  console.log(`Minimum game logic frame time: ${minLogic} nanoseconds`);
  console.log(`Minimum rendering frame time: ${minRender} nanoseconds`);
  console.log(`Maximum game logic frame time: ${maxLogic} nanoseconds`);
  console.log(`Maximum rendering frame time: ${maxRender} nanoseconds`);
}

main();

