const assert = require('assert')
const fs = require('fs')

let input = fs.readFileSync(0, {encoding: 'utf-8'})
  .trim().split('\n\n')[0]
  .split('\n')

let p1
let p2

for (let t = 0; ; t++) {
  let a = (t+1) % 7
  let b = (t+2) % 13
  let c = (t+3+2) % 3
  let d = (t+4+2) % 5
  let e = (t+5) % 17
  let f = (t+6+7) % 19
  let g = (t+7) % 11
  if (a == 0 && b == 0 && c == 0 && d == 0 && e == 0 && f == 0 && !p1) {
    p1 = t
  }
  if (a == 0 && b == 0 && c == 0 && d == 0 && e == 0 && f == 0 && g == 0) {
    p2 = t
    break
  }
}

console.log(p1)
console.log(p2)
