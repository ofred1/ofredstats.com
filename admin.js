/* Admin actions are authorized again inside Supabase, never by this UI alone. */
(async()=>{
const $=id=>document.getElementById(id),client=window.ofredAuth;
let board,version,dirty=false,busy=false,editing=null;
const esc=x=>String(x??'').replace(/[&<>"']/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
const label=p=>p[p.selection].name+' '+(p.market==='Spread'?(p.line>0?'+':'')+p.line:'ML');
const tell=(text,error=false)=>{$('status').textContent=text;$('status').style.color=error?'#b7424d':'#147b50';};
async function rpc(name,args){const {data,error}=await client.rpc(name,args);if(error)throw Error(error.message);return data;}
async function action(fn){if(busy)return;busy=true;$('workspace').inert=true;try{await fn();}catch(e){tell(e.message,true);}finally{busy=false;$('workspace').inert=false;}}
function receive(row){if(!row?.payload)throw Error('Current board not found.');board=row.payload;version=row.version;dirty=false;render();}
const singles=()=>board.picks||[];
function render(){
 $('date').value=board.date;$('next-date').value=new Date(Date.parse(board.date+'T12:00:00Z')+86400000).toISOString().slice(0,10);
 const all=[...singles(),...(board.hot_take?[board.hot_take]:[])];
 $('pick-list').innerHTML=all.length?all.map(p=>'<article class="pick-row"><div><strong>'+esc(label(p))+'</strong><small>'+esc(p.away.name)+' vs '+esc(p.home.name)+' · '+(p.ocs==null?'Hot Take':p.ocs+'% OCS')+(p.id===board.daily_pick_id?' · Daily Pick':'')+((board.ofred_pick_ids||[]).includes(p.id)?' · OFred pick':'')+'</small></div><div class="row-actions"><button data-edit="'+esc(p.id)+'">Edit</button><button data-delete="'+esc(p.id)+'">Remove</button><label>Result<select data-result="'+esc(p.id)+'"><option value="">Pending</option>'+['win','loss','push','void'].map(r=>'<option value="'+r+'">'+r+'</option>').join('')+'</select></label></div></article>').join(''):'<p>No picks on this board.</p>';
 $('parlay-choices').innerHTML=singles().map(p=>'<label class="check"><input type="checkbox" value="'+esc(p.id)+'"> '+esc(label(p))+'</label>').join('');
 $('parlay-list').innerHTML=['suggested_parlays','ofred_parlays'].flatMap(key=>(board[key]||[]).map(p=>'<div class="pick-row"><span><strong>'+esc(key==='ofred_parlays'?'OFred':'Suggested')+' '+p.pick_ids.length+'-Leg Parlay</strong><small>'+p.pick_ids.map(id=>esc(label(singles().find(x=>x.id===id)))).join(' + ')+'</small></span><button data-remove-parlay="'+esc(p.id)+'" data-section="'+key+'">Remove</button></div>')).join('');
 $('draft').textContent=dirty?'Unsaved changes':'Published board loaded';
}
function changed(){dirty=true;render();}
function resetForm(){editing=null;$('pick-form').reset();$('pick-save').textContent='Add to draft';$('cancel-edit').hidden=true;marketUI();}
function marketUI(){$('line').required=$('market').value==='Spread';$('line-label').hidden=$('market').value!=='Spread';$('ocs').required=!$('hot').checked;$('ocs-label').hidden=$('hot').checked;}
function team(name){return {name:name.trim(),full_name:name.trim()};}
$('market').onchange=marketUI;$('hot').onchange=marketUI;
$('pick-form').onsubmit=e=>{e.preventDefault();try{
 const hot=$('hot').checked;
 if(hot&&board.hot_take&&board.hot_take.id!==editing)throw Error('Remove or edit the existing Hot Take first.');
 if(hot&&($('daily').checked||$('personal').checked))throw Error('Hot Take is separate from Daily and OFred picks.');
 const old=[...singles(),board.hot_take].find(p=>p?.id===editing);
 const p={id:editing||'pick-'+crypto.randomUUID(),date:board.date,away:team($('away').value),home:team($('home').value),
 selection:$('selection').value,market:$('market').value,line:$('market').value==='Spread'?Number($('line').value):null,
 ocs:hot?null:Number($('ocs').value),result:'pending',neutral_site:$('neutral').checked};
 if(p.away.name===p.home.name)throw Error('Choose different teams.');
 if($('time').value)p.start_time=$('time').value+':00'+$('offset').value;
 if(old?.game_id)p.game_id=old.game_id;
 p.note=$('note').value.trim();
 if(hot){board.picks=singles().filter(x=>x.id!==p.id);board.hot_take=p;}
 else {if(board.hot_take?.id===p.id)board.hot_take=null;board.picks=[...singles().filter(x=>x.id!==p.id),p];}
 board.ofred_pick_ids=(board.ofred_pick_ids||[]).filter(id=>id!==p.id);
 if($('personal').checked)board.ofred_pick_ids.push(p.id);
 if(board.daily_pick_id===p.id)board.daily_pick_id=null;
 if($('daily').checked)board.daily_pick_id=p.id;
 for(const key of ['suggested_parlays','ofred_parlays'])board[key]=(board[key]||[]).filter(x=>x.pick_ids.every(id=>singles().some(p=>p.id===id)));
 changed();resetForm();tell('Added to draft. Use Publish board to make it live.');
 }catch(e){tell(e.message,true);}};
$('cancel-edit').onclick=resetForm;
$('pick-list').onclick=e=>{
 const edit=e.target.closest('[data-edit]'),del=e.target.closest('[data-delete]');
 if(edit){const p=[...singles(),board.hot_take].find(x=>x?.id===edit.dataset.edit);editing=p.id;
 $('away').value=p.away.name;$('home').value=p.home.name;$('market').value=p.market;$('selection').value=p.selection;
 $('line').value=p.line??'';$('ocs').value=p.ocs??'';$('hot').checked=board.hot_take?.id===p.id;
 $('daily').checked=board.daily_pick_id===p.id;$('personal').checked=(board.ofred_pick_ids||[]).includes(p.id);
 $('neutral').checked=!!p.neutral_site;$('note').value=p.note||'';
 $('time').value=p.start_time?.slice(0,16)||'';$('offset').value=p.start_time?.slice(-6)||'-05:00';
 $('pick-save').textContent='Update draft';$('cancel-edit').hidden=false;marketUI();$('pick-form').scrollIntoView({behavior:'smooth'});
 }
 if(del){const id=del.dataset.delete;board.picks=singles().filter(p=>p.id!==id);if(board.hot_take?.id===id)board.hot_take=null;
 if(board.daily_pick_id===id)board.daily_pick_id=null;board.ofred_pick_ids=(board.ofred_pick_ids||[]).filter(x=>x!==id);
 for(const key of ['suggested_parlays','ofred_parlays'])board[key]=(board[key]||[]).filter(p=>!p.pick_ids.includes(id));
 changed();resetForm();}
};
$('parlay-add').onclick=()=>{const ids=[...$('parlay-choices').querySelectorAll('input:checked')].map(x=>x.value);if(ids.length<2){tell('Select at least two picks.',true);return;}
 const key=$('parlay-kind').value;board[key]??=[];board[key].push({id:'parlay-'+crypto.randomUUID(),title:(key==='ofred_parlays'?'OFred’s ':'Suggested ')+ids.length+'-Leg Parlay',pick_ids:ids,result:'pending'});changed();};
$('parlay-list').onclick=e=>{const t=e.target.closest('[data-remove-parlay]');if(t){board[t.dataset.section]=board[t.dataset.section].filter(p=>p.id!==t.dataset.removeParlay);changed();}};
$('date').onchange=()=>{board.date=$('date').value;for(const p of [...singles(),board.hot_take].filter(Boolean))p.date=board.date;changed();};
$('publish').onclick=()=>action(async()=>{
 if([...singles(),board.hot_take].some(p=>p&&p.date!==board.date))throw Error('Pick dates do not match the board.');
 receive(await rpc('ofred_admin_save',{p_board:board,p_version:version}));tell('Board published.');
});
$('reload').onclick=()=>{if(dirty&&!confirm('Discard unsaved draft changes?'))return;action(async()=>{receive(await rpc('ofred_admin_board'));resetForm();tell('Board reloaded.');});};
$('settle').onclick=()=>{
 if(dirty){tell('Publish draft changes before settling.',true);return;}
 const results={};for(const s of document.querySelectorAll('[data-result]')){if(!s.value){tell('Choose a result for every pick.',true);return;}results[s.dataset.result]=s.value;}
 if(!$('next-date').value){tell('Choose the new board date.',true);return;}
 if(!confirm('Archive these results, update records and streaks, and clear the board for '+$('next-date').value+'?'))return;
 action(async()=>{receive(await rpc('ofred_admin_settle',{p_results:results,p_next_date:$('next-date').value,p_version:version}));resetForm();tell('Results recorded and board cleared.');});
};
async function members(){
 const rows=await rpc('ofred_admin_members');
 $('members').innerHTML=rows.map(u=>'<div class="pick-row"><div><strong>'+esc(u.email)+'</strong><small>'+(u.confirmed?'Email confirmed':'Email not confirmed')+' · '+(u.approved?'Approved':'Pending approval')+'</small></div>'+(u.admin?'<span>Owner</span>':'<button data-member="'+esc(u.id)+'" data-approve="'+(!u.approved)+'">'+(u.approved?'Revoke access':'Approve')+'</button>')+'</div>').join('')||'<p>No accounts yet.</p>';
}
$('members').onclick=e=>{const t=e.target.closest('[data-member]');if(t)action(async()=>{await rpc('ofred_admin_approve',{p_user:t.dataset.member,p_approved:t.dataset.approve==='true'});await members();tell('Member access updated.');});};
$('refresh-members').onclick=()=>action(members);
window.addEventListener('beforeunload',e=>{if(dirty){e.preventDefault();e.returnValue='';}});
try{
 if(!client)throw Error('Account service unavailable.');
 const {data:{session},error}=await client.auth.getSession();if(error)throw error;
 if(!session){$('gate').textContent='Sign in with your owner account to open admin.';return;}
 if(!await rpc('ofred_is_admin')){$('gate').textContent='This account does not have admin access.';return;}
 receive(await rpc('ofred_admin_board'));await members();$('gate').hidden=true;$('workspace').hidden=false;
 client.auth.onAuthStateChange(event=>{if(event==='SIGNED_OUT')location.reload();});
 const response=await fetch('/rankings.json');if(response.ok){const data=await response.json();$('teams').innerHTML=(data.rankings||[]).map(t=>'<option value="'+esc(t.team)+'"></option>').join('');}
}catch(e){tell('Admin setup may still be needed: '+e.message,true);}
marketUI();
})();
