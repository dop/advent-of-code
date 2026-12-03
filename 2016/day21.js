const assert = require('assert')
const fs = require('fs')

let instructions = fs.readFileSync(0, {encoding: 'utf-8'})
  .trim().split('\n\n')[0]
  .split('\n')

function scramble(input, instructions) {
  input = input.split('')
  let N = input.length
  for (let instruction of instructions) {
    if (instruction.startsWith('swap position')) {
      let [i, j] = instruction.match(/\d+/g).map(Number)
      let tmp = input[i]
      input[i] = input[j]
      input[j] = tmp
    }
    else if (instruction.startsWith('swap letter')) {
      let [a, b] = instruction.match(/( . | .$)/g).map(c => c.trim())
      for (let i = 0; i < N; i++) {
        if (input[i] == a)
          input[i] = b
        else if (input[i] == b)
          input[i] = a
      }
    }
    else if (instruction.startsWith('rotate right')) {
      let [p] = instruction.match(/\d+/).map(Number)
      p%=N
      let rotated = Array(N)
      for (let j = 0; j < N; j++) {
        rotated[j] = input[(N+j-p)%N]
      }
      input = rotated
    }
    else if (instruction.startsWith('rotate left')) {
      let [p] = instruction.match(/\d+/).map(Number)
      p%=N
      let rotated = Array(N)
      for (let j = 0; j < N; j++) {
        rotated[j] = input[(p+j)%N]
      }
      input = rotated
    }
    else if (instruction.startsWith('rotate based')) {
      let p = input.indexOf(instruction.at(-1))
      if (p >= 4)
        p += 2
      else
        p += 1
      p%=N
      let rotated = Array(N)
      for (let j = 0; j < N; j++) {
        rotated[j] = input[(N+j-p)%N]
      }
      input = rotated
    }
    else if (instruction.startsWith('reverse')) {
      let [i, j] = instruction.match(/\d+/g).map(Number)
      while (i < j) {
        let tmp = input[i]
        input[i] = input[j]
        input[j] = tmp
        i++
        j--
      }
    }
    else if (instruction.startsWith('move')) {
      let [k, l] = instruction.match(/\d+/g).map(Number)
      if (k < l) {
        let c = input[k]
        for (let i = k; i <= l; i++) {
          input[i] = input[i+1]
        }
        input[l] = c
      } else if (k > l) {
        let c = input[k]
        for (let i = k; i >= l; i--) {
          input[i] = input[i-1]
        }
        input[l] = c
      }
    }
  }
  return input.join('')
}

assert.equal(scramble('abcdefgh', instructions), "gbhcefad")

// let input = '_'.repeat(8)
// for (let i = 0; i < input.length; i++) {
//   let x = input.slice(0, i) + 'a' + input.slice(i+1)
//   console.log(x, scramble(x, [
//     'rotate based a'
//   ]))
// }

for (let i = 0; i < instructions.length; i++) {
  let subset = instructions.slice(i, i+1)
  let scrambled, unscrambled
  try {
    scrambled = scramble('abcdefgh', subset)
    unscrambled = unscramble(scrambled, subset)
    assert.equal('abcdefgh', unscrambled)
  } catch (e) {
    console.error('>', subset.at(-1))
    console.log('>', scrambled, unscrambled)
    process.exit(1)
  }
}

function unscramble(input, instructions) {
  input = input.split('')
  let N = input.length
  for (let instruction of instructions.toReversed()) {
    // console.log('>', instruction)
    // console.log(input.join(''))
    if (instruction.startsWith('swap position')) {
      let [i, j] = instruction.match(/\d+/g).map(Number)
      let tmp = input[i]
      input[i] = input[j]
      input[j] = tmp
    }
    else if (instruction.startsWith('swap letter')) {
      let [a, b] = instruction.match(/( . | .$)/g).map(c => c.trim())
      for (let i = 0; i < N; i++) {
        if (input[i] == a)
          input[i] = b
        else if (input[i] == b)
          input[i] = a
      }
    }
    else if (instruction.startsWith('rotate left')) {
      let [p] = instruction.match(/\d+/).map(Number)
      p%=N
      let rotated = Array(N)
      for (let j = 0; j < N; j++) {
        rotated[j] = input[(N+j-p)%N]
      }
      input = rotated
    }
    else if (instruction.startsWith('rotate right')) {
      let [p] = instruction.match(/\d+/).map(Number)
      p%=N
      let rotated = Array(N)
      for (let j = 0; j < N; j++) {
        rotated[j] = input[(p+j)%N]
      }
      input = rotated
    }
    else if (instruction.startsWith('rotate based')) {
      // a_______ _a______ 1 2
      // _a______ ___a____ 2 4
      // __a_____ _____a__ 3 6
      // ___a____ _______a 4 8
      // ____a___ __a_____ 5 3
      // _____a__ ____a___ 6 5
      // ______a_ ______a_ 7 7
      // _______a a_______ 8 1
      const map_back = {
        1: 0,
        3: 1,
        5: 2,
        7: 3,
        2: 4,
        4: 5,
        6: 6,
        0: 7,
      }
      let p = input.indexOf(instruction.at(-1))
      let b = map_back[p]
      if (b < p) {
        let n = p - b
        let rotated = Array(N)
        for (let j = 0; j < N; j++) {
          rotated[j] = input[(n+j)%N]
        }
        input = rotated
      }
      else if (b > p) {
        let n = b - p
        let rotated = Array(N)
        for (let j = 0; j < N; j++) {
          rotated[j] = input[(N+j-n)%N]
        }
        input = rotated
      }
    }
    else if (instruction.startsWith('reverse')) {
      let [i, j] = instruction.match(/\d+/g).map(Number)
      while (i < j) {
        let tmp = input[i]
        input[i] = input[j]
        input[j] = tmp
        i++
        j--
      }
    }
    else if (instruction.startsWith('move')) {
      let [k, l] = instruction.match(/\d+/g).map(Number).reverse()
      if (k < l) {
        let c = input[k]
        for (let i = k; i <= l; i++) {
          input[i] = input[i+1]
        }
        input[l] = c
      } else if (k > l) {
        let c = input[k]
        for (let i = k; i >= l; i--) {
          input[i] = input[i-1]
        }
        input[l] = c
      }
    }
    // console.log(input.join(''))
  }
  return input.join('')
}

const unscrambled = unscramble("fbgdceah", instructions)

assert.notEqual(unscrambled, "bdefgach")

console.log(unscrambled)
