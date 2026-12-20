import {readFileSync} from 'node:fs'
import {simulate} from './model.js'
import assert from 'node:assert/strict'
const cases = JSON.parse(readFileSync(process.argv[2]))
let count=0
for(const expected of cases) {
  const r=simulate(expected.input)
  const actual={rw:r.gap('rw'),adaptive:r.gap('v'),B:r.B.map(t=>t.v),D:r.D.map(t=>t.v),
    rateB:r.B.map(t=>.3*t.a),rateD:r.D.map(t=>.3*t.a),resp:r.response('v'),rwResp:r.response('rw')}
  for(const [name,values] of Object.entries(actual)) {
    assert.equal(values.length,expected[name].length)
    values.forEach((v,i)=>{
      assert(Math.abs(v-expected[name][i])<1e-12,JSON.stringify({input:expected.input,name,i,v,expected:expected[name][i]}))
      count++
    })
  }
}
console.log(count,'values matched across',cases.length,'settings.')
