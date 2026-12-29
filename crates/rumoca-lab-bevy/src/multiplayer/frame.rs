use std::collections::VecDeque;
use std::time::{Duration, Instant};

pub type Pose = [f64;7];

#[derive(Debug,Clone,PartialEq)]
pub struct Snapshot {
    pub id: u32,
    pub pose: Pose,
    pub links: Vec<Pose>,
    pub stamp: f64,
}

fn valid(row:&Pose)->bool{
    let norm=row[3..].iter().map(|v|v*v).sum::<f64>();
    (0.25..=2.25).contains(&norm) && row.iter().all(|v| (*v as f32).is_finite())
}

impl Snapshot {
    fn valid(&self,max_links:usize)->bool{
        self.links.len()<=max_links && self.stamp>=0. && (self.stamp as f32).is_finite()
            && valid(&self.pose) && self.links.iter().all(valid)
    }

    // The browser sends Render.id, pose, nLinks, padded linkPose rows, then its monotonic clock.
    pub(super) fn encode(&self,max_links:usize)->Option<Vec<u8>>{
        if !self.valid(max_links){return None}
        let length=4*(10+7*max_links);
        let mut bytes=Vec::with_capacity(length);
        let rows=std::iter::once(self.id as f64).chain(self.pose)
            .chain(std::iter::once(self.links.len() as f64))
            .chain(self.links.iter().flatten().copied());
        for v in rows {bytes.extend_from_slice(&(v as f32).to_le_bytes())}
        bytes.resize(length-4,0);
        bytes.extend_from_slice(&(self.stamp as f32).to_le_bytes());
        Some(bytes)
    }

    pub(super) fn decode(bytes:&[u8],max_links:usize)->Option<Self>{
        if bytes.len()!=4*(10+7*max_links) {return None}
        let floats:Vec<_>=bytes.chunks_exact(4).map(|b|
            f64::from(f32::from_le_bytes([b[0],b[1],b[2],b[3]]))).collect();
        let (id,count)=(floats[0] as u32,floats[8] as usize);
        if floats[0]!=f64::from(id) || floats[8]!=count as f64 || count>max_links ||
            floats.iter().any(|value|!value.is_finite()){return None}
        let links=floats[9..9+count*7].chunks_exact(7).map(|row|row.try_into().ok()).collect::<Option<_>>()?;
        let frame=Self{id,pose:floats[1..8].try_into().ok()?,links,stamp:*floats.last()?};
        frame.valid(max_links).then_some(frame)
    }
}

#[derive(Clone, Debug, Default)]
pub struct Timeline {
    samples: VecDeque<(Instant,Snapshot)>,
}
impl Timeline {
    pub(super) fn receive(&mut self,now:Instant,row:Snapshot)->bool{
        if let Some((_,last))=self.samples.back()
            && (row.stamp<=last.stamp || row.id!=last.id){return false;}
        if self.samples.len()==8{self.samples.pop_front();}
        self.samples.push_back((now,row));
        true
    }

    pub fn latest(&self)->Option<&Snapshot>{
        self.samples.back().map(|(_,frame)|frame)
    }

    /// Convert sender time to local presentation time without comparing either clock's epoch.
    pub fn at(&self,now:Instant)->Option<(&Snapshot,&Snapshot,f32)>{
        let (arrival,latest)=self.samples.back()?;
        if now.saturating_duration_since(*arrival)>Duration::from_secs(3){return None;}
        let when=self.samples.iter().map(|(at,f)| f.stamp+now.saturating_duration_since(*at).as_secs_f64())
            .fold(latest.stamp,f64::max)-0.15;
        let mut previous=&self.samples.front()?.1;
        for (_,next) in self.samples.iter().skip(1){
            if when<=next.stamp{
                let fraction=((when-previous.stamp)/(next.stamp-previous.stamp)).clamp(0.,1.) as f32;
                return Some((previous,next,fraction))
            }
            previous=next;
        }
        Some((latest,latest,0.))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn frame(stamp:f64)->Snapshot{
        let pose=[1.,2.,3.,1.,0.,0.,0.];
        Snapshot{id:0,pose,links:vec![pose;3],stamp}
    }
    #[test]
    fn check_shape_and_quaternions(){
        let source=frame(5.);
        let bytes=source.encode(6).unwrap();
        assert_eq!(bytes.len(),208);
        assert_eq!(Snapshot::decode(&bytes,6),Some(source));
        assert!(Snapshot::decode(&bytes,5).is_none());
        for (index,value) in [(8,7.),(8,1.5),(4,0.),(12,0.),(1,f32::NAN),(51,-0.5)]{
            let mut bad=bytes.clone();
            bad[index*4..index*4+4].copy_from_slice(&value.to_le_bytes());
            assert!(Snapshot::decode(&bad,6).is_none());
        }
    }
    #[test]
    fn delay_samples_without_rewind_or_extrapolation(){
        let start=Instant::now();
        let mut track=Timeline::default();
        for i in 0..4 {
            assert!(track.receive(start+Duration::from_millis(i*100), frame(i as f64*0.1+10.)));
        }
        assert!(!track.receive(start,frame(10.2)));
        let (left,right,t)=track.at(start+Duration::from_millis(300)).unwrap();
        assert_eq!((left.stamp,right.stamp),(10.1,10.2));
        assert!((t-0.5).abs()<0.00001);
        assert!(track.at(start+Duration::from_secs(4)).is_none());
    }
}
