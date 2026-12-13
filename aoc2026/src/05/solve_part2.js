require('./fancy_microwave.js'); 

displays = new Set("0");
newDisplays = new Set();

while (true) {
  previousSize = displays.size;

  for (display of displays) {
    for (button of buttons) {
      newDisplays.add(button(display));
    }
  }

  newDisplays = new Set([...newDisplays].filter(str => str.length <= 4));
  displays = displays.union(newDisplays);

  if (displays.size === previousSize) {
    break;
  }
}

sum = 0;
for (display of displays) {
  sum += parseInt(display, 10);
}

console.log(sum);