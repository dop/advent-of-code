const assert = require('assert')

let input = 3005290

function run(N) {
  let next = new Uint32Array(N)
  for (let i = 0; i < N; i++) {
    next[i] = (i+1)%N
  }
  let i = 0
  while (next[i] != i) {
    let j = next[i]
    // console.log(i+1, 'takes', j+1, 'presents')
    next[i] = next[j]
    i = next[j]
  }
  return i+1
}

function josephus_number(N) {
  let i = 1;
  while (i << 1 < N) {
    i <<= 1
  }
  return ((N-i) << 1) + 1
}

// assert.equal(run(input), josephus_number(input))
console.log(josephus_number(input))

function run2(N) {
  let left = new Uint32Array(N)
  let right = new Uint32Array(N)
  let next = new Uint32Array(N)
  for (let i = 0; i < N; i++) {
    left[i] = (i-1+N) % N
    right[i] = (i+1) % N
    next[i] = (i+(N>>1)) % N
  }
  let i = 0
  while (right[i] != i) {
    let n = next[i]
    // console.log(N.toString().padStart(3, ' '), i+1, "takes", n+1, 'presents')
    if (N % 2 == 1) {
      let j = i
      while (j != n) {
        next[j] = right[next[j]]
        j = right[j]
      }
    } else {
      let j = right[n]
      while (j != i) {
        next[j] = left[next[j]]
        j = right[j]
      }
      next[i] = left[n]
    }
    right[left[n]] = right[n]
    left[right[n]] = left[n]
    N--
    i = right[i]
  }
  return i+1
}

function magic(N) {
  let i = 1
  while (i*3 < N) i *= 3

  if (i == N)
    return N

  let j = i*3

  if ((j-i)/2 >= N-i)
    return N-i
  else
    return N-i+Math.max(0,N-i*2)
}

// for (let i = 1; i < 3**5; i++) {
//   assert.equal(run2(i), magic(i), i)
// }

console.log( magic(input) )
