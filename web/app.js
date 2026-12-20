import {explore} from './model.js'

const el = id => document.getElementById(id)
const all = selector => [...document.querySelectorAll(selector)]
const radio = name => document.querySelector('input[name="'+name+'"]:checked')?.value
const number = id => Number(el(id).value)
const html = (id, value) => { el(id).innerHTML = value }
const show = parts => Object.entries(parts).forEach(([id,value])=>html(id,value))
const saved = new Map(), attempts = [], notes = []
let data, design, caseName, claim
async function read(name) {
  const response = await fetch(name+'.json')
  if (!response.ok) throw Error('Cannot read '+name)
  return response.json()
}
function message(id, text) {
  const p = document.createElement('p')
  p.className = 'msg'
  p.textContent = text
  el(id+'_msg').replaceChildren(p)
}

// Only the generated R markup is parsed. The reader's text stays plain text.
function render(target, markup, reason='') {
  target.innerHTML = markup
  target.querySelectorAll('.answered-choice').forEach(span=>{
    if (span.textContent !== 'WRITTEN_REASON') return
    if (reason) span.textContent = reason
    else span.parentElement.remove()
  })
}
function addNotes(entries, reason='') {
  for (const entry of entries) {
    const n = {...entry, time:new Date().toLocaleTimeString()}
    for (const [k,v] of Object.entries(n)) {
      if (typeof v !== 'string') continue
      n[k] = reason ? v.replaceAll('WRITTEN_REASON',()=>reason) :
        v.replace(/(?: (?:Reason for choosing it|Reason|You added|Further assumption|Your own version|Quantities to follow|To examine): )?WRITTEN_REASON/g,'')
    }
    notes.push(n)
    all('details.note[open]').forEach(node=>node.open=false)
    const note = document.createElement('details')
    note.className='note'
    note.open=true
    const append = (parent,tag,text='',cls='')=>{
      const node=document.createElement(tag)
      node.textContent=text
      node.className=cls
      parent.append(node)
      return node
    }
    const header=append(note,'summary')
    append(header,'span',n.step+', '+n.topic,'note-step')
    append(header,'span',n.question,'note-q')
    for(const [key,title] of [['answer','You'],['result','Result'],['settings','Settings'],['open','Still open']]){
      if(!n[key]) continue
      if(key==='settings'){
        const details=append(note,'details','','note-settings')
        append(details,'summary',title)
        append(details,'p',n[key])
      } else {
        const p=append(note,'p')
        append(p,'span',title+': ','note-label')
        p.append(n[key])
      }
    }
    if(notes.length===1) el('notes').replaceChildren()
    el('notes').prepend(note)
  }
}
function download() {
  const date=new Date().toISOString().slice(0,10)
  const text=notes.map(n=>[n.step+', '+n.topic+' ('+n.time+')','Question: '+n.question,'You: '+n.answer,
    n.result && 'Result: '+n.result, n.settings && 'Settings: '+n.settings, n.open && 'Still open: '+n.open
  ].filter(Boolean).join('\n')).join('\n\n')
  const link=document.createElement('a')
  link.download='thinking-with-models-notes-'+date+'.txt'
  link.href=URL.createObjectURL(new Blob(['Thinking with Computational Models — '+date+'\n\n'+(text||'The notes are empty.')],{type:'text/plain;charset=utf-8'}))
  document.body.append(link)
  link.click()
  link.remove()
  setTimeout(()=>URL.revokeObjectURL(link.href),30000)
}

function sliders() {
  for(const s of all('.js-range-slider:not([type=range])')) {
    s.type='range'
    for(const key of ['min','max','step']) s[key]=s.dataset[key]
    s.defaultValue=s.value=s.dataset.from
    const value=document.createElement('output')
    value.htmlFor.add(s.id)
    value.value=s.value
    el(s.id+'-label').append(value)
  }
}
function visibility() {
  for(const panel of all('[data-display-if]')) {
    const condition=panel.dataset.displayIf
    panel.toggleAttribute('data-open',condition==='true' ||
      (condition.startsWith('output.done_') && saved.has(condition.slice(12))) ||
      (condition==='output.f_revealed' && saved.has('f2') && (!design?.hasFirst || saved.has('f3'))) ||
      (condition==="input.x_rule == 'sigmoid'" && radio('x_rule')==='sigmoid'))
  }
}
function milestone(id,done) {
  document.dispatchEvent(new CustomEvent('milestone',{detail:{name:'done_'+id,done}}))
}
const descriptions={
  p1_values:'Learned values over training',p1_error:'Prediction error by trial',
  p_cont_curves:'Learning with continued training',p_cont_gap:'Difference with continued training',
  p2_curves:'Learning about the pear',p2_gap:'Learned value difference between D and B',
  p3_runs:'Effects of changing the adaptive model',p3_ga:'Effects of associability carryover',
  p3_gap:'Effect of value carryover on the gap',p3_grid:'Comparison across carryover settings',
  p3_training:'Effects of compound training',p3_rule:'Effect of the associability rule',
  p4_functions:'Probability of a yes response',p4_differences:'Response differences across trials',
  e_records:'Responses by trial',e_participants:'Participant differences',e_contrast:'Contrast between the lights',
  e_scores:'Candidate scores',f_scores_zero:'Scores including the zero model',
  f_contrast_truth:'Comparison with the generating model',p_ddm:'Response times under the two settings'
}
const carryIndex = id=>Math.round(number(id)*20)
function figures() {
  const training=number('n3_compound')+'-'+Math.round(number('n3_eta')*100)
  const rule=radio('r3_rule')+'-'+radio('r3_c')
  const ga=carryIndex('ga'), gv=carryIndex('gv')
  const suffix={p1_error:number('t1_trial'),p3_ga:ga,p3_gap:gv,p3_grid:gv,
    p3_training:training,p3_rule:rule,p4_functions:Number(saved.has('q4b'))}
  const tables={t1_table:data.trials[suffix.p1_error],ga_text:data.carry[ga].ga_text,
    gv_text:data.carry[gv].gv_text,n3_text:data.training[training],r3_text:data.rules[rule]}
  if(el('t_k')) Object.assign(tables,data.pear[radio('t_model')+'-'+number('t_k')])
  for(const [id,value] of Object.entries(tables)) {
    if(el(id)._rendered!==value) {
      html(id,value)
      el(id)._rendered=value
    }
  }
  for(const box of all('#panel-1 .shiny-plot-output')){
    if(box.closest('.shiny-panel-conditional:not([data-open])')) continue
    const id=box.id
    const key=/^[ef]_/.test(id)?caseName:(suffix[id]??'')
    if(key==null) continue
    const src='plots/'+id+key+'.png'
    if(box.firstElementChild?.getAttribute('src')===src) continue
    const img=new Image()
    img.alt=descriptions[id]||'Model results'
    img.decoding='async'
    img.src=src
    box.replaceChildren(img)
  }
}
function update() {
  sliders()
  visibility()
  figures()
}
function drawExplore() {
  const settings={}
  for(const key of ['n2','eta','gv','ga','gamma','theta']) settings[key]=number('x_'+key)
  settings.c=Number(radio('x_c'))
  settings.rule=radio('x_rule')
  settings.change=radio('x_change')
  show(explore(settings,data.explore[settings.change]))
  visibility()
}
function resetInputs(panel) {
  for(const input of all('#'+panel+' input')) {
    if(input.type==='range') {
      input.value=input.defaultValue
      el(input.id+'-label').querySelector('output').value=input.value
    } else input.checked=input.defaultChecked
  }
}
function reset(full, initial=false) {
  for(const id of [...saved.keys()].reverse()) {
    if(full || /^[efx]/.test(id)) {
      saved.delete(id)
      milestone(id,false)
    }
  }
  design=caseName=null
  if(full) {
    claim='support'
    attempts.length=0
    if(!initial) resetInputs('panel-1')
    for(const [id,value] of Object.entries(data.initial)) {
      if(!['first_trials','full_table'].includes(id)) html(id,value)
    }
    for(const id of ['q1a_result','q4_tries','q3d_claim','cmp_msg']) html(id,'')
    html('q3d',data.revisions['support-10'].form)
  }
  for(const [id,q] of Object.entries(data.common)) {
    if(el(id) && (full||id.startsWith('x')) && !(id==='q1a' && initial)) html(id,q.form)
  }
  html('e_case',data.initial.e_case)
  html('e_design',data.design[radio('e_design_set')].form)
  update()
  if(initial) html('notes','<p class="muted">Your answers will appear here as you go.</p>')
  if(!initial) {
    if(full) {
      const start=document.querySelector('.opening')
      start.tabIndex=-1
      start.focus()
      start.scrollIntoView()
    } else document.querySelector('[data-step-target="5"]').click()
  }
}

async function submit(id) {
  const set=radio('e_design_set')
  const q = id==='e_design' ? data.design[set] :
    id==='q3d' ? data.revisions[claim+'-'+carryIndex('gv')] :
    data.common[id] || design.forms[id]
  const choices=q.keys.map(k=>radio(id+'_'+k))
  const reason=el(id+'_reason')?.value.trim()||''
  if(choices.some(v=>!v)) return message(id,'Choose an answer to each question first.')
  if(q.required && !reason) return message(id,'Write a sentence about your reasoning before continuing.')
  const answer=q.answers[choices.join('|')||'written']
  if(id==='e_design') {
    const name=[set,...choices].join('-')
    const controls=all('#e_case input,#e_design input,#e_design button,#e_design textarea')
    controls.forEach(node=>node.disabled=true)
    message(id,'Loading the selected design…')
    try {
      design=await read(name)
    } catch {
      controls.forEach(node=>node.disabled=false)
      return message(id,'The design could not load. Check your connection and try again.')
    }
    caseName=name
    show(design.parts)
    for(const [key,question] of Object.entries(design.forms)) html(key,question.form)
  }
  saved.set(id,{answer,reason})
  render(el(id),answer.html,reason)
  addNotes(answer.notes,reason)
  if(id==='q1b') {
    const first=saved.get('q1a')
    render(el('q1a_result'),first.answer.extra,first.reason)
    addNotes(first.answer.later,first.reason)
  }
  if(id==='q3b') {
    claim=choices[0]
    render(el('q3d_claim'),answer.extra,reason)
  }
  if(id==='q3d') html('q3d_claim','')
  if(id==='q4b') html('resp_table',data.initial.full_table)
  update()
  milestone(id,true)
}

function compare(id) {
  html('cmp_msg','')
  if(id==='cmp_another') {
    el(id).parentElement.remove()
    const n=attempts.length+1
    el('cmp').insertAdjacentHTML('beforeend',data.initial.cmp.replace(/cmp_(choice|go|reason)_1/g,'cmp_$1_'+n))
    for(const input of all('#cmp_choice_'+n+' input')) {
      if(attempts.some(a=>a.choice===input.value)) input.closest('.radio').remove()
    }
    el('cmp_choice_'+n).querySelector('.item-label').textContent='Which comparison would you try next?'
    return
  }
  const n=attempts.length+1
  const checking=id.startsWith('cmp_check_')
  const {choice,reason}=checking ? attempts.at(-1) :
    {choice:radio('cmp_choice_'+n),reason:el('cmp_reason_'+n).value.trim()}
  if(!choice) return message('cmp','Choose a comparison first.')
  if(!reason) return message('cmp','Add a sentence about what you hope to learn.')
  const entry=data.comparison[choice]
  const answer=checking ? entry[radio('cmp_tells_'+choice)] : entry
  if(!answer) return message('cmp','Choose an answer first.')
  if(!checking) attempts.push({choice,reason})
  const wrapper=document.createElement('div')
  render(wrapper,answer.html,reason)
  el(id).closest('.try').replaceWith(...wrapper.childNodes)
  addNotes(answer.notes,reason)
  if(choice==='pear') {
    for(const q of ['q2c','q2d']) html(q,data.common[q].form)
  }
  update()
}
function statements() {
  const picked=all('#f5_pick input:checked').map(node=>node.value)
  html('f5',design.unselected)
  const selected=document.createElement('div')
  selected.innerHTML=design.selected
  const rows=selected.querySelectorAll('.statement')
  all('#f5 .statement').forEach((row,i)=>{
    if(picked.includes(String(i+1))) row.replaceWith(rows[i])
  })
  const note={...design.notes[0]}
  if(picked.length) note.answer='Selected statements '+picked.join(', ')+'.'
  addNotes([note])
  saved.set('f5',true)
  update()
  milestone('f5',true)
}
function tryRule() {
  const attempt=data.tries[radio('q4_try_rule')+'-'+number('q4_try_q')]
  const list=el('q4_tries').querySelector('tbody')
  if(!list) html('q4_tries',attempt.html)
  else {
    const tmp=document.createElement('div')
    tmp.innerHTML=attempt.html
    list.append(...tmp.querySelectorAll('tbody tr'))
  }
  addNotes(attempt.notes)
}
function activate(link) {
  all('#tabs a').forEach(node=>{
    node.classList.toggle('active',node===link)
    node.parentElement.classList.toggle('active',node===link)
    node.setAttribute('aria-current',node===link?'page':'false')
  })
  all('.tab-pane').forEach(panel=>panel.classList.toggle('active','#'+panel.id===link.hash))
  if(link.hash==='#panel-2') drawExplore()
}
async function unpack() {
  if (typeof DecompressionStream==='function') {
    try {
      const encoded=atob(el('payload').textContent)
      const bytes=Uint8Array.from(encoded, char=>char.charCodeAt(0))
      const stream=new Blob([bytes]).stream().pipeThrough(new DecompressionStream('deflate'))
      return await new Response(stream).json()
    } catch { /* Older browsers use the uncompressed copy below. */ }
  }
  return read('inquiry')
}
const ready=unpack().then(result=>{
  data=result
  reset(true,true)
  document.body.dataset.ready='true'
}).catch(error=>{
  console.error(error)
  data=null
  el('retry').hidden=false
})
document.addEventListener('click',async event=>{
  const button=event.target.closest('.action-button,#tabs a,#notes_download')
  if(!button) return
  event.preventDefault()
  await ready
  if(!data || !button.isConnected) return
  const id=button.id
  if(button.closest('#tabs')) return activate(button)
  if(id==='notes_download') return download()
  if(id==='restart'||id==='e_again') return reset(id==='restart')
  if(id==='x_reset') { resetInputs('panel-2'); return drawExplore() }
  if(id.startsWith('cmp_')) return compare(id)
  if(id==='q4_try_go') return tryRule()
  if(id==='f5_go') return statements()
  if(id.endsWith('_go')) await submit(id.slice(0,-3))
})
document.addEventListener('input',({target})=>{
  if(!data || !target.matches('input')) return
  if(target.type==='range') el(target.id+'-label').querySelector('output').value=target.value
  if(target.closest('#panel-2')) return drawExplore()
  if(target.name==='e_design_set') {
    const reason=el('e_design_reason').value
    const values=all('#e_design input:checked').map(node=>[node.name,node.value])
    html('e_design',data.design[target.value].form)
    el('e_design_reason').value=reason
    for(const [name,value] of values) document.querySelector('input[name="'+name+'"][value="'+value+'"]').checked=true
  }
  if(target.type==='range'||['t_model','r3_rule','r3_c'].includes(target.name)) figures()
})
