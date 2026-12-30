//! Local peer for packages/lab/check-native-rooms.mjs.
use rumoca_lab_bevy::multiplayer::{Directory,Network,Room};
use std::{env,thread,time::{Duration,Instant}};

fn main()->rumoca_lab_bevy::Result<()>{
    let port:u16=env::args().nth(1).ok_or("Expected loopback relay port")?.parse()?;
    let settings=serde_json::json!({"discoveryRelays":[format!("ws://127.0.0.1:{port}")],"stunServers":[]});
    let network=Network::parse(&serde_json::to_vec(&settings)?)?;
    let mut browser=Directory::browse(network.clone(),"city")?;
    let mut room=Room::join(network,"city",7)?;
    let mut received=0;
    let mut listed=false;
    let mut disconnected=false;
    let start=Instant::now();
    let pose=[-2.75,5.,1.,1.,0.,0.,0.];
    while start.elapsed()<Duration::from_secs(95){
        if let Some(state)=browser.latest() && !listed &&
            state.listings.iter().any(|l|l.fleet==8 && l.count==3){
            listed=true;
            println!("discovered");
        }
        if let Some(state)=room.changes(){
            if let Some(error)=state.error{return Err(error.into())}
            if !state.refused.is_empty(){return Err("Protocol rejected".into())}
            if received==1 && state.peers.is_empty() && !disconnected {
                disconnected=true;
                println!("left");
            }
            for track in state.peers.values(){
                if let Some(remote)=track.latest(){
                    if remote.pose!=[12.5,-7.,0.,1.,0.,0.,0.] || remote.links.len()!=6 || remote.links[5][0]!=15.0{
                        return Err("Wrong browser pose or link rows".into());
                    }
                    if received==0 || (disconnected && received==1){
                        received+=1;
                        println!("received {received}");
                    }
                }
            }
        }
        let mut links=vec![pose;6];
        links[2][1]=9.25;
        room.publish(0,pose,links);
        if received==2 && listed{
            thread::sleep(Duration::from_millis(950));
            return Ok(())
        }
        thread::sleep(Duration::from_millis(20));
    }
    Err("Peer exchange timed out".into())
}
