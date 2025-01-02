const assert = require('assert')
const fs = require('fs')

let input = '00101000101111010'.split('').map(d => d.charCodeAt(0)-'0'.charCodeAt())

function fill_and_checksum(N) {
  while (input.length < N) {
    input = [...input, 0, ...input.toReversed().map(bit => +!bit)]
  }

  let checksum = input.slice(0, N)
  let next = []
  while (checksum.length % 2 == 0) {
    for (let i = 0; i < checksum.length; i += 2) {
      next.push(+(checksum[i] == checksum[i+1]))
    }
    checksum = next
    next = []
  }

  return checksum.join('')
}

function fill_and_checksum_2(N) {
  let buf = new Uint8Array(N)

  for (let i = 0; i < input.length; i++)
    buf[i] = input[i]

  let j = input.length
  while (1) {
    for (let i = 0; i < j && i < N; i++) {
      buf[j+i+1] = +!buf[j-1-i]
    }
    if (j > N)
      break
    j = j * 2 + 1
  }

  while (N % 2 == 0) {
    for (let i = 0, j = 0; i < N; i += 2, j++) {
      buf[j] = +(buf[i] == buf[i+1])
    }
    N /= 2
  }

  let str = ''
  for (let i = 0; i < N; i++)
    str += buf[i]
  return str
}

let checksum_1 = fill_and_checksum_2(272)
assert.equal(checksum_1, '10010100110011100')
console.log(checksum_1)

let checksum_2 = fill_and_checksum_2(35_651_584)
assert.equal(checksum_2, '01100100101101100')
console.log(checksum_2)
