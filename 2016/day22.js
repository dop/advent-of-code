const assert = require('assert')
const fs = require('fs')

let input = fs.readFileSync(0, {encoding: 'utf-8'})
  .trim().split('\n\n')[0]
  .split('\n')

let W = 0, H = 0
let nodes =
  new Map(
    input.slice(2).map(row => {
      let [x, y, size, used, avail] = row.match(/\d+/g).map(Number)
      W=Math.max(W,x)
      H=Math.max(H,y)
      return [x+','+y, {size, used, avail}]
    })
  )

let viable = 0
for (let a of nodes) {
  for (let b of nodes) {
    if (a[0] != b[0])
      viable += b[1].avail >= a[1].used && a[1].used > 0
  }
}
console.log(viable)

function print(U, D) {
  for (let r = 0; r <= H; r++) {
    for (let c = 0; c <= W; c++) {
      if (c==0 && r==0)
        process.stdout.write('X')
      else if (c == W && r == 0)
        process.stdout.write('G')
      else {
        let node = nodes.get(c+','+r)
        if (node.used === 0)
          process.stdout.write('_')
        else if (U?.has(c+','+r))
          process.stdout.write((D.get(c+','+r)%10).toString())
        else if (node.used <= 89)
          process.stdout.write('.')
        else
          process.stdout.write('#')
      }
    }
    process.stdout.write('\n')
  }
}

const {Heap} = require('../heap')

let target = [36, 0]
let in_bounds = (x, y) => 0 <= x && x <= W && 0 <= y && y <= H
let moves = [[0, 1], [1, 0], [0, -1], [-1, 0]]
let [xy0, node0] = Array.from(nodes).find(([xy, n]) => n.used == 0)

let start = xy0.split(',').map(Number)

function dijkstra() {
  let P = new Map
  let D = new Map
  let V = new Set
  let H = new Heap((a, b) => a[0] <= b[0])
  H.insert([0, start])
  while (H.peak()) {
    let [d, xy, prev] = H.remove()
    let k = xy+''
    V.add(k)
    if (D.get(k) && D.get(k) >= d) {
      continue
    } else {
      D.set(k, Math.min(d, D.get(k) ?? Infinity))
      P.set(k, prev+'')
    }
    if (target[0] == xy[0] && target[1] == xy[1]) {
      //return [D, P]
      continue
    } else {
      for (let [dx, dy] of moves) {
        let nx = xy[0]+dx
        let ny = xy[1]+dy
        let node = nodes.get([nx,ny]+'')
        if (!V.has([nx,ny]+'') && in_bounds(nx,ny) && node.used <= node0.avail)
          H.insert([d+1, [nx,ny], xy])
      }
    }
  }
  return [D, P]
}

let [D, P] = dijkstra()

let next = '36,0'
let U = new Set
while (next) {
  U.add(next)
  next = P.get(next)
}

print(U, D)

let X = D.get('36,0')
console.log(X, '+ 36*5 + 1 =', X+36*5+1)
console.log(X+36*5+1)

