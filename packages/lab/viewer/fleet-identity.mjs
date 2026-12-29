const storageKey='ocean-web-peer-id';
let peerId;

// Session storage is scoped to a tab, but a new tab can inherit a copy from
// its opener. Only a reload may reuse a previously stored ID.
export function fleetPeerId(create){
  if(peerId)return peerId;
  try{
    const saved=sessionStorage.getItem(storageKey);
    if(/^[a-z0-9]{20}$/i.test(saved)&&performance.getEntriesByType('navigation')[0]?.type==='reload')
      return peerId=saved;
  }catch{}
  peerId=create();
  try{sessionStorage.setItem(storageKey,peerId);}catch{}
  return peerId;
}
