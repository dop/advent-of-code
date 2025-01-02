const assert = require('assert')
const crypto = require('crypto')

let input = 'zpqevtbw'
let window = Array(1001)

let md5 = (str) => crypto.createHash('md5').update(str).digest('hex')
let md5i = (i) => md5(input+i)

let stretched_md5i = (i) => {
  let h = md5i(i)
  for (let i = 0; i < 2016; i++) {
    h = md5(h)
  }
  return h
}

function find_n(n, word, strict) {
  for (let i = 0; i <= word.length-n; i++) {
    let ok = true
    for (let j = 0; j < n-1; j++) {
      if (word[i] != word[i+j+1]) {
        ok = false
        break
      }
    }
    if (ok) {
      return !strict || word[i] != word[i+n] ? word[i] : undefined
    }
  }
}

function find_64th_key(hash_fn) {
  let count = 0
  for (let i = 0; ; i++) {
    let c = find_n(3, window[i%1001])
    if (c) {
      for (let j = 0; j < 1000; j++) {
        let hh = window[(i+j+1)%1001]
        assert(hh, i+j+1)
        if (find_n(5, hh) === c) {
          if (++count == 64) {
            return i
          }
        }
      }
    }
    window[i%1001] = hash_fn(i+1001)
  }
}

for (let i = 0; i < 1001; i++) {
  window[i] = md5i(i)
}
console.log(find_64th_key(md5i))

for (let i = 0; i < 1001; i++) {
  window[i] = stretched_md5i(i)
}
console.log(find_64th_key(stretched_md5i))

// too high 22551
