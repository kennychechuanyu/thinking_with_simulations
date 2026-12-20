// The same discrete trials as shiny_app/R/engine.R. Always use both cues'
// pre-trial values when updating a pair, including the error comparison.
export function simulate({n2, eta, gv, ga, c, change, rule, gamma, theta}) {
  const cue = () => ({v:0, a:.5, rw:0})
  function learn(self, other, salience, learning) {
    const error = 1 - self.v
    return {
      v: self.v + salience*self.a*error,
      a: Math.max(.01, Math.min(1, self.a + learning*((1-other.v)-error))),
      rw: self.rw + .12*(1-(self.rw+other.rw))
    }
  }
  function train(first, offset) {
    let tone = cue(), light = cue()
    for (let i=0; i<first; i++) tone = learn(tone, cue(), .3, eta)
    const learning = change === 'prevent' ? 0 : eta
    for (let i=0; i<n2; i++) {
      const next = learn(tone, light, .3*(1+offset), learning)
      light = learn(light, tone, .3, learning)
      tone = next
    }
    const start = {rw:gv*light.rw, v:gv*light.v,
      a:.5 + (change === 'remove' ? 0 : ga)*(light.a-.5)}
    const trials = [start]
    for (let i=0; i<10; i++) trials.push(learn(trials[i], cue(), .3, change === 'supply' ? 0 : eta))
    return {light, trials}
  }
  const b = train(10,0), d = train(0,c)
  const probability = v => rule === 'threshold' ? Number(v>theta) : 1/(1+Math.exp(-gamma*(v-theta)))
  const gap = key => d.trials.map((t,i) => t[key]-b.trials[i][key])
  const response = key => d.trials.slice(0,10).map((t,i) => probability(t[key])-probability(b.trials[i][key]))
  return {apple:[b.light,d.light], B:b.trials, D:d.trials, gap, response}
}

const num = v => (v+1e-12).toFixed(3).replace(/^0\./,'.')
const prob = v => v===0 || v===1 ? String(v) : num(v)
const rw = 'Rescorla–Wagner'
const cells = values => values.map(v=>'<td>'+v+'</td>').join('')
const cues = '<th class="cue-B">B</th><th class="cue-D">D</th>'

function chart(title, series, min, max, start=0, width=720) {
  const x = i => 64 + i*(width-82)/(10-start)
  const y = v => 229 - 169*(v-min)/(max-min)
  const label = (x,y,text,attr='') => '<text x="'+x+'" y="'+y+'" '+attr+'>'+text+'</text>'
  const line = (x1,y1,x2,y2,stroke) => '<line x1="'+x1+'" y1="'+y1+'" x2="'+x2+'" y2="'+y2+'" stroke="'+stroke+'"/>'
  let out = '<svg role="img" aria-label="'+title+'" viewBox="0 0 '+width+' 284" font-size="14" fill="#282d32">'
  out += label(12,18,title,'font-weight="600"')
  for(let i=0;i<=4;i++) {
    const v = min+i*(max-min)/4
    out += line(64,y(v),width-18,y(v),'#ddd')
    out += label(57,y(v)+5,Number(v.toFixed(3)),'text-anchor="end"')
  }
  out += line(64,y(0),width-18,y(0),'#888')
  for(let i=0;i<=10-start;i++) out += label(x(i),249,i+start,'text-anchor="middle"')
  out += label(width/2,275,start ? 'Pear trial' : 'Pear trials completed','text-anchor="middle"')
  let left = 64
  for(const [name,color,values] of series) {
    out += line(left,40,left+19,40,color) + label(left+24,45,name)
    left += 53+name.length*8.6
    const dash = name===rw ? ' stroke-dasharray="6 4"' : ''
    const points = values.map((v,i)=>x(i)+','+y(v)).join(' ')
    out += '<polyline fill="none" stroke="'+color+'" stroke-width="2.4"'+dash+' points="'+points+'"/>'
    values.forEach((v,i)=>{
      out += '<circle cx="'+x(i)+'" cy="'+y(v)+'" r="3" fill="'+color+'"><title>'+name+' · '+(i+start)+' · '+v.toFixed(4)+'</title></circle>'
    })
  }
  return out+'</svg>'
}

export function explore(s, copy) {
  const r = simulate(s)
  const supply = s.change==='supply'
  const model = supply ? 'Supply' : 'Adaptive model'
  const [b,d] = r.apple, [B] = r.B, [D] = r.D
  const row = (title,u,v) => '<tr>'+cells([title,prob(u),prob(v)])+'</tr>'
  const summary = '<p>The first two rows show the adaptive model at the end of the compound trials. The others show the starting states for the pear trials.</p>'+
    '<div class="scroll-x" tabindex="0" role="region" aria-label="Starting states"><table class="values"><thead><tr><th></th>'+cues+'</tr></thead><tbody>'+
    row('Learned value for the apple',b.v,d.v)+row('Associability at the end of the compound trials',b.a,d.a)+
    row('Learned value for the pear at the start',B.v,D.v)+
    (supply?'':row('Associability at the start of the pear trials',B.a,D.a))+
    row(supply?'Fixed learning rate during the pear trials':'Learning rate on the first pear trial',.3*B.a,.3*D.a)+
    '</tbody></table></div><p>Under '+rw+', B starts the pear trials at '+prob(B.rw)+' and D at '+prob(D.rw)+', with learning rate .12 for both lights.</p>'
  const table = '<table class="values grouped"><thead><tr><th></th>'+
    [rw,model,supply?'Fixed learning rate':'Associability'].map(h=>'<th colspan="2"><span>'+h+'</span></th>').join('')+
    '</tr><tr><th>After pear trial</th>'+cues.repeat(3)+'</tr></thead><tbody>'+
    r.B.map((u,i)=>{
      const v = r.D[i], factor = supply ? .3 : 1
      return i ? '<tr>'+cells([i, ...[u.rw,v.rw,u.v,v.v,u.a*factor,v.a*factor].map(num)])+'</tr>' : ''
    }).join('')+'</tbody></table>'
  const curves = (title,key) => chart(title+' · Learned value',[['B','#ac472e',r.B.map(t=>t[key])],['D','#13658a',r.D.map(t=>t[key])]],0,1,0,365)
  const lines = fn => [[rw,'#ad5226',fn('rw')],[model,'#125976',fn('v')]]
  const gaps = lines(r.gap)
  if (s.change!=='none') gaps.unshift(['Unchanged','#b7c8ce',simulate({...s,change:'none'}).gap('v')])
  const vals = gaps.flatMap(line=>line[2])
  const responses = lines(r.response)
  const delta = responses.flatMap(line=>line[2])
  return {...copy,
    x_change_explanation:copy.x_change_explanation.replace(/rate is [\d.]+, and D's is [\d.]+ /,
      "rate is "+num(.3*B.a)+", and D's is "+num(.3*D.a)+". "),
    x_summary:summary, x_table:table,
    x_curves:'<div class="curves">'+curves(rw,'rw')+curves(model,'v')+'</div>',
    x_gap:chart('Learned value for the pear, D minus B',gaps,Math.min(-.02,...vals),Math.max(.25,...vals)),
    x_resp:chart('Probability of yes, D minus B',responses,Math.min(-.05,...delta),Math.max(1.05,...delta),1)
  }
}
