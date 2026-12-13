// [n]
function append(n) {
  return str => str === "0" ? n : `${str}${n}`;
}

// [*n]
function multiplyBy(n) {
  return str => `${parseInt(str) * n}`;
}

// [/n]
function divideBy(n) {
  return str => `${Math.floor(parseInt(str) / n)}`;
}

// [n1->n2]
function replace(n1, n2) {
  return str => str.replaceAll(n1, n2);
}

// [oct]
function oct() {
  return str => parseInt(str, 10).toString(8);
}

// [bksp]
function bksp() {
  return str => str.length === 1 ? "0" : str.substr(0, str.length - 1);
}

// [*6] [4] [oct] [7] [bksp] [*9] [1->9] [/2] [0->9]
buttons = [
  multiplyBy(6),
  append("4"),
  oct(),
  append("7"),
  bksp(),
  multiplyBy(9),
  replace("1", "9"),
  divideBy(2),
  replace("0", "9")
];
