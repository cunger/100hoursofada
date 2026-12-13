require('./fancy_microwave.js'); 

displays = new Set();

for (button1 of buttons) {
  displays.add(button1("0"));
  for (button2 of buttons) {
    displays.add(button2(button1("0")));
    for (button3 of buttons) {
      displays.add(button3(button2(button1("0"))));
    }
  }
}

sum = 0;
for (display of displays) {
  sum += parseInt(display, 10);
}

console.log(sum);