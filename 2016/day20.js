const assert = require('assert')
const fs = require('fs')

let input = fs.readFileSync(0, {encoding: 'utf-8'})
  .trim().split('\n\n')[0]
  .split('\n')
  .map(line => line.split('-').map(Number))

function merge_ranges(ranges) {
  let sorted = ranges.toSorted((a, b) => a[0] - b[0])
  let merged = [sorted[0]]
  for (let i = 1; i < sorted.length; i++) {
    let [a, b] = sorted[i]
    let merge = false
    for (let j = 0; j < merged.length; j++) {
      let  [aa, bb] = merged[j]
      if (!(b+1 < aa || a-1 > bb)) {
        merged[j] = [Math.min(a, aa), Math.max(b, bb)]
        merge = true
        break
      }
    }
    if (!merge)
      merged.push(sorted[i])
  }
  return merged
}

let merged = merge_ranges(input)

console.log(merged[0][1]+1)


let allowed = 0
let last_b = merged[0][1]
for (let i = 1; i < merged.length; i++) {
  allowed += merged[i][0] - last_b - 1
  last_b = merged[i][1]
}

console.log(allowed)
