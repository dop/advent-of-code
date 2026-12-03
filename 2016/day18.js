let input = '^.....^.^^^^^.^..^^.^.......^^..^^^..^^^^..^.^^.^.^....^^...^^.^^.^...^^.^^^^..^^.....^.^...^.^.^^.^'

function run(input, iterations) {
  let L = input.length
  let row = new Uint8Array(L+2)
  let prev = new Uint8Array(L+2)
  for (let i = 0; i < L; i++)
    row[i+1] = +(input[i] == '^')

  let count = 0
  for (let r = 0; r < iterations; r++) {
    for (let i = 0; i < L; i++) {
      count += !row[i+1]
      prev[i+1] = row[i+1]
    }
    for (let i = 0; i < L; i++) {
      let c = i+1
      let x = prev[c-1]
      let y = prev[c]
      let z = prev[c+1]
      if (x && y && !z)
        row[c] = 1
      else if (!x && y && z)
        row[c] = 1
      else if (x && !y && !z)
        row[c] = 1
      else if (!x && !y && z)
        row[c] = 1
      else
        row[c] = 0
    }
  }
  return count
}

console.log(run(input, 40)) // 1974

console.log(run(input, 400_000))
