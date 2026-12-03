let crypto = require('crypto')
let {Heap} = require('../heap')

let input = 'dmypynyp'

let md5 = (str) => crypto.createHash('md5').update(str).digest('hex')

const W = 4
const H = 4

let in_bounds = (r, c) => 0 <= r && r < H && 0 <= c && c < W
let is_open = (dir) => 'b' <= dir && dir <= 'f'

function run(input) {
  // let V = new Set
  let H = new Heap((a, b) => a[0] <= b[0])
  H.insert([0, [0, 0], ''])
  let longest = ''
  let shortest = ''
  while (H.peak()) {
    let [d, [r, c], path] = H.remove()
    if (r == 3 && c == 3) {
      if (!shortest || shortest.length > path.length)
        shortest = path
      if (longest.length < path.length)
        longest = path
    } else {
      let [U, D, L, R] = md5(input+path).slice(0, 4)
      if (is_open(U) && in_bounds(r-1, c))
        H.insert([d+1, [r-1, c], path+'U'])
      if (is_open(D) && in_bounds(r+1, c))
        H.insert([d+1, [r+1, c], path+'D'])
      if (is_open(L) && in_bounds(r, c-1))
        H.insert([d+1, [r, c-1], path+'L'])
      if (is_open(R) && in_bounds(r, c+1))
        H.insert([d+1, [r, c+1], path+'R'])
    }
  }
  return {longest, shortest}
}

let {shortest, longest} = run(input)

console.log( shortest )
console.log( longest.length )
