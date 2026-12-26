use super::{Network,profile,spawn_worker};
use serde::{Deserialize,Serialize};
use std::{collections::BTreeMap, io, time::{Duration, Instant, SystemTime}};
use tokio::sync::{mpsc,watch};
use tryst::{nostr::{self,Keys},relay::{Relay, RelayEvent}};

#[derive(Clone,Debug,Deserialize,Serialize,PartialEq)]
pub struct Listing{
    pub fleet:u32,
    pub count:u8,
    pub protocol:String,
}

impl Listing{
    pub fn new(world:&str,fleet:u32,count:u8)->Option<Self>{
        let profile=profile(world)?;
        Some(Self{fleet,count,protocol:profile.protocol.clone()})
    }
    fn valid(&self)->bool{
        (1..=1_000_000).contains(&self.fleet)&&(1..=10).contains(&self.count)&&self.protocol.len()<=256
    }
}

#[derive(Default,Clone)]
pub struct DirectoryState{
    pub listings:Vec<Listing>,
    pub online:bool,
}

pub struct Directory(watch::Receiver<DirectoryState>);

impl Directory{
    pub fn browse(network:Network,world:&str)->io::Result<Self>{
        let topic=network.directory_topic(world);
        let (updates,events)=watch::channel(DirectoryState::default());
        spawn_worker(async move{
            let mut directory=Discovery::new(&network,topic);
            tokio::select!{
                _=updates.closed()=>{},
                _=directory.browse(&updates)=>{},
            }
        })?;
        Ok(Self(events))
    }
    pub fn latest(&mut self)->Option<DirectoryState>{
        self.0.has_changed().ok()?.then(||self.0.borrow_and_update().clone())
    }
}

fn seconds()->u64{
    SystemTime::now().duration_since(SystemTime::UNIX_EPOCH).unwrap_or_default().as_secs()
}

struct Discovery{
    keys:Keys,
    topic:String,
    connections:Vec<Relay>,
    active:Vec<bool>,
    events:mpsc::UnboundedReceiver<RelayEvent>,
}

impl Discovery{
    fn new(network:&Network,topic:String)->Self{
        let (sender,events)=mpsc::unbounded_channel();
        let connections:Vec<_>=network.discovery_relays.iter().enumerate()
            .map(|(i,url)|Relay::open(i,url,Default::default(),sender.clone())).collect();
        Self{keys:Keys::generate(),topic,active:vec![false;connections.len()],connections,events}
    }

    fn send(&self,content:&str,only:Option<usize>){
        let message=self.keys.event(&self.topic,content,seconds());
        for (i,relay) in self.connections.iter().enumerate(){
            if self.active[i] && only.is_none_or(|socket|socket==i){relay.send(message.clone());}
        }
    }

    fn process(&mut self,event:RelayEvent,greeting:&str)->Option<String>{
        match event{
            RelayEvent::Up(i)=>{
                self.active[i]=true;
                let (_,request)=nostr::subscribe(&[&self.topic],seconds().saturating_sub(60));
                self.connections[i].send(request);
                self.send(greeting,Some(i));
            }
            RelayEvent::Down(i)=>self.active[i]=false,
            RelayEvent::Text(_,text)=>return contents(&text,&self.topic,seconds()),
        }
        None
    }

    async fn browse(&mut self,updates:&watch::Sender<DirectoryState>){
        let mut entries=BTreeMap::new();
        let mut interval=tokio::time::interval(Duration::from_secs(12));
        loop{
            tokio::select!{
                Some(event)=self.events.recv()=>{
                    if let Some(payload)=self.process(event,"\"list\"")
                        && let Ok(row)=serde_json::from_str::<Listing>(&payload)
                        && row.valid() && (entries.len()<128 || entries.contains_key(&row.fleet)){
                        entries.insert(row.fleet,(Instant::now(),row));
                    }
                }
                _=interval.tick()=>self.send("\"list\"",None),
            }
            entries.retain(|_,(time,_)|time.elapsed()<Duration::from_secs(35));
            let listings:Vec<_>=entries.values().map(|(_,row)|row.clone()).collect();
            let online=self.active.contains(&true);
            updates.send_if_modified(|state|{
                if state.online==online && state.listings==listings{return false}
                *state=DirectoryState{online,listings};
                true
            });
        }
    }
}

fn contents(text:&str,topic:&str,now:u64)->Option<String>{
    if text.len()>2048{return None;}
    let v:serde_json::Value=serde_json::from_str(text).ok()?;
    if v[0]!="EVENT" || now.abs_diff(v[2]["created_at"].as_u64()?)>=150{return None;}
    let tags=v[2]["tags"].as_array()?;
    if !tags.iter().any(|t|t[0]=="x"&&t[1]==topic){return None}
    Some(v[2]["content"].as_str()?.to_owned())
}

pub(super) async fn publish(network:&Network,world:&str,mut offered:watch::Receiver<Listing>){
    let mut directory=Discovery::new(network,network.directory_topic(world));
    let mut body=serde_json::to_string(&*offered.borrow()).unwrap();
    let mut last_answer=None::<Instant>;
    let mut interval=tokio::time::interval(Duration::from_secs(12));
    loop{
        tokio::select!{
            Some(event)=directory.events.recv()=>{
                if directory.process(event,&body).as_deref()!=Some("\"list\""){continue}
                if last_answer.is_some_and(|t|t.elapsed()<Duration::from_millis(1200)){continue}
            },
            changed=offered.changed()=>{
                if changed.is_err(){return}
                body=serde_json::to_string(&*offered.borrow_and_update()).unwrap();
            },
            _=interval.tick()=>{},
        }
        directory.send(&body,None);
        last_answer=Some(Instant::now());
    }
}

#[cfg(test)]
mod tests{
    use super::*;
    #[test]
    fn only_current_listings_for_this_world(){
        let event=r#"["EVENT","sub",{"created_at":1000,"tags":[["x","city/rooms"]],"content":"123"}]"#;
        assert_eq!(contents(event,"city/rooms",1070).as_deref(),Some("123"));
        assert!(contents(event,"city/rooms",1151).is_none());
        assert!(contents(event,"ocean/rooms",1001).is_none());
        assert!(!Listing::new("city",1,0).unwrap().valid());
    }
}
