//! Trystero peers for the web viewer's Rendered rooms. The Modelica session
//! owns local state. Peers may only publish poses for their own scene subtree.
mod config;
mod directory;
mod frame;
pub mod street;

pub use config::{Network,Profile,profile};
pub use directory::{Directory,DirectoryState,Listing};
pub use frame::{Pose,Snapshot,Timeline};
use config::DEFAULTS;
use std::{collections::{BTreeMap,BTreeSet},future::Future,io,thread,time::{Duration,Instant}};
use tokio::sync::watch;
use tryst::{join::{self,RoomEvent,RoomHandle},wire::Payload};

fn spawn_worker(worker:impl Future<Output=()>+Send+'static)->io::Result<()>{
    let runtime=tokio::runtime::Builder::new_current_thread().enable_all().build()?;
    thread::Builder::new().name("rumoca-lab-bevy network".into()).spawn(move||runtime.block_on(worker))?;
    Ok(())
}

#[derive(Debug,Clone,Default)]
pub struct RoomState {
    pub peers:BTreeMap<String,Timeline>,
    pub refused:BTreeSet<String>,
    pub error:Option<String>,
    pub online:bool,
}

impl RoomState{
    pub fn status(&self)->String{
        if let Some(error)=&self.error{return error.clone()}
        if !self.refused.is_empty(){return "A player uses a different protocol".into()}
        if !self.peers.is_empty(){return format!("{} players",self.peers.len()+1)}
        if self.online{"Waiting for players".into()}else{"Connecting to relays".into()}
    }
}

/// Both directions hold only the current state. Dropping the handle leaves the room.
pub struct Room{
    poses:watch::Sender<Option<Snapshot>>,
    incoming:watch::Receiver<RoomState>,
    start:Instant,
}

impl Room{
    pub fn join(network:Network,world:&str,fleet:u32)->io::Result<Self>{
        let listing=Listing::new(world,fleet,1).filter(|_|(1..=1_000_000).contains(&fleet))
            .ok_or_else(||io::Error::other("Unsupported world or fleet number"))?;
        let (poses,outgoing)=watch::channel(None);
        let (updates,incoming)=watch::channel(RoomState::default());
        let world=world.to_owned();
        spawn_worker(async move{
            let join=join::join(network.room(&world,fleet));
            let mut room=tokio::select!{
                _=updates.closed()=>return,
                result=join=>match result{
                    Ok(handle)=>handle,
                    Err(e)=>{
                        updates.send_modify(|s|s.error=Some(format!("Cannot join fleet | {e}")));
                        return
                    }
                },
            };
            let (offer,offered)=watch::channel(listing);
            updates.send_modify(|s|s.online=true);
            let limit=DEFAULTS.rooms[&world].max_links;
            tokio::select!{
                _=updates.closed()=>{},
                _=directory::publish(&network,&world,offered)=>{},
                _=exchange(&mut room,limit,&updates,outgoing,offer)=>{},
            }
            room.leave().await;
        })?;
        Ok(Self{poses,incoming,start:Instant::now()})
    }

    pub fn publish(&self,id:u32,pose:Pose,links:Vec<Pose>){
        let stamp=self.start.elapsed().as_secs_f64();
        self.poses.send_replace(Some(Snapshot{id,pose,links,stamp}));
    }

    pub fn changes(&mut self)->Option<RoomState>{
        self.incoming.has_changed().unwrap_or_else(|_|self.incoming.borrow().has_changed())
            .then(||self.incoming.borrow_and_update().clone())
    }
}

async fn exchange(room:&mut RoomHandle,max_links:usize,updates:&watch::Sender<RoomState>,
    mut outgoing:watch::Receiver<Option<Snapshot>>,offer:watch::Sender<Listing>){
    let action=&DEFAULTS.rendered;
    let protocol=offer.borrow().protocol.clone();
    let period=Duration::from_millis(action.period_ms);
    let mut clock=tokio::time::interval(period);
    clock.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    let mut state=RoomState{online:true,..Default::default()};
    loop{
        tokio::select!{
            event=room.next_event()=>{
                let Some(event)=event else {
                    updates.send_modify(|s|s.error=Some("Disconnected".into()));
                    return
                };
                if let RoomEvent::Joined(peer)=event{
                    let payload=Payload::Text(protocol.clone());
                    let _=room.send(&action.hello,payload,None,Some(&peer)).await;
                }else if state.handle(event,&protocol,max_links){
                    let count=state.peers.len() as u8+1;
                    if offer.borrow().count!=count{offer.send_modify(|row|row.count=count);}
                    updates.send_replace(state.clone());
                }
            },
            _=clock.tick()=>{
                if state.peers.is_empty() || !outgoing.has_changed().unwrap_or(false){continue}
                let bytes=outgoing.borrow_and_update().as_ref().and_then(|p|p.encode(max_links));
                if let Some(data)=bytes{
                    for peer in state.peers.keys(){
                        let send=room.send(&action.pose,Payload::Binary(data.clone()),None,Some(peer));
                        let _=tokio::time::timeout(period,send).await;
                    }
                }
            },
        }
    }
}

impl RoomState{
    fn handle(&mut self,event:RoomEvent,protocol:&str,max_links:usize)->bool{
        let actions=&DEFAULTS.rendered;
        match event{
            RoomEvent::Relays{up,..}=>std::mem::replace(&mut self.online,up>0)!=(up>0),
            RoomEvent::Left(peer)=>self.peers.remove(&peer).is_some()||self.refused.remove(&peer),
            RoomEvent::Message{peer,message} if message.action==actions.hello=>{
                if self.peers.contains_key(&peer)||self.refused.contains(&peer){return false}
                if message.payload==Payload::Text(protocol.into()) && self.peers.len()<9{
                    self.peers.insert(peer,Timeline::default());
                }else if self.refused.len()<10{self.refused.insert(peer);}
                true
            }
            RoomEvent::Message{peer,message} if message.action==actions.pose=>{
                let Some(timeline)=self.peers.get_mut(&peer) else{return false};
                let Payload::Binary(data)=message.payload else{return false};
                let Some(frame)=Snapshot::decode(&data,max_links) else{return false};
                timeline.receive(Instant::now(),frame)
            }
            _=>false
        }
    }
}
