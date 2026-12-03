const assert = require('assert')
const fs = require('fs')

function readCode(filename) {
  return fs.readFileSync(filename, {encoding: 'utf-8'})
    .trim().split('\n\n')[0]
    .split('\n')
    .map(line => line.split(' '))
}

function init_state(a) {
  return {
    i: 0,
    registers: [a, 0, 0, 0],
    code: readCode('./day23.txt'),
  }
}

function run(limit, state) {
  let {i, code, registers: [a, b, c, d]} = state
  let registers = { a, b, c, d }
  let val = x => x in registers ? registers[x] : Number(x)
  let counter = 0
  while (i < code.length && counter++ < limit) {
    let [ins, x, y] = code[i]
    switch (ins) {
    case 'cpy':
      if (y in registers)
        registers[y] = val(x)
      i++
      break
    case 'inc':
      if (x in registers)
        registers[x]++
      i++
      break
    case 'dec':
      if (x in registers)
        registers[x]--
      i++
      break
    case 'jnz':
      if (val(x))
        i += val(y)
      else
        i++
      break
    case 'tgl':
      let j = val(x)
      let k = i+j
      if (j != 0 && code[k]) {
        let k = i + j
        if (code[k].length == 2) {
          switch (code[k][0]) {
          case 'inc':
            code[k][0] = 'dec'
            break
          default:
            code[k][0] = 'inc'
            break
          }
        } else if (code[k].length == 3) {
          switch (code[k][0]) {
          case 'jnz':
            code[k][0] = 'cpy'
            break
          default:
            code[k][0] = 'jnz'
            break
          }
        }
      }
      i++
      break
    }
  }
  return {i, code, registers: [registers.a, registers.b, registers.c, registers.d]}
}

// module.exports = {run, init_state}

function fib(n) {
  if (n == 1)
    return 1
  if (n == 2)
    return 1
  return fib(n-1) + fib(n-2)
}

// b = a-1
// a = (a-1)*a

// b -= 1 ;; 10
// c = b*2

// 6     9638
// 7    13958
// 8    49238
// 9   371798
// 10 3637718
