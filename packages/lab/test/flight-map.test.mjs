// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {chartPoint,chartHeading,chartRunways} from '../viewer/flight-map.mjs';
import {departureFrame} from '../viewer/earth-grid.mjs';

const rad=Math.PI/180;
const close=(a,b)=>assert.ok(Math.abs(a-b)<1e-8, a+' vs '+b);

test('chart uses the same departure-centred Mercator scale as the geographic cells',()=>{
  const origin={latitude:60,longitude:179.99};
  const point=chartPoint(origin,0,0);
  close(point.latitude,origin.latitude);
  close(point.longitude,origin.longitude);
  const next=chartPoint(origin,6378137*.5*rad,500);
  close(next.longitude,-179.01);
  close(next.v-point.v,500/point.metres);
  assert.ok(next.latitude<origin.latitude);
});

test('north-up heading adds the launch rotation, runway directions turn exactly once in the cockpit',()=>{
  for(const heading of [0,90,219,359]){
    const departure={east:430,north:-50,heading,length:1250,width:30,runway:'A'};
    const origin={departures:[departure,{runway:'B'}],elevation:0};
    const angle=heading*rad;
    const frame=departureFrame(origin,'A');
    const north={x:0,y:Math.SQRT1_2,z:0,w:Math.SQRT1_2};
    close(Math.cos(chartHeading(frame,north)),Math.cos(angle));
    close(Math.sin(chartHeading(frame,north)),Math.sin(angle));
    for(const rotation of [0,Math.PI/2,angle]){
      const [axis]=chartRunways(origin.departures,430,50,rotation,.1);
      const [[x,y],[u,v]]=axis.pavement;
      close(axis.dx,Math.sin(angle-rotation));
      close(axis.dy,-Math.cos(angle-rotation));
      close(u-x,125*axis.dx);
      close(v-y,125*axis.dy);
      assert.deepEqual(axis.ends,['A','B']);
    }
  }
});
