// SPDX-License-Identifier: Apache-2.0
// Optional loopback transport for a user-guide installation with the compiled Modelica study.
import http from 'node:http';
import {spawn} from 'node:child_process';
import {mkdtemp, readFile, rm, access} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';

const binary=path.resolve(process.argv[2] ?? 'Trainer.Study');
await access(binary);
let running=false;
const server=http.createServer(async(req,res)=>{
    // Only a locally served guide may spend CPU on a new simulation.
    const origin=req.headers.origin;
    if(!origin || !/^http:\/\/(127\.0\.0\.1|localhost)(:\d+)?$/.test(origin)) {
        res.writeHead(403).end();return;
    }
    res.setHeader('Access-Control-Allow-Origin',origin);
    res.setHeader('Vary','Origin');
    if(req.method==='GET' && req.url==='/ready'){res.writeHead(200).end('ready');return;}
    if(req.method!=='POST'||req.url!=='/study'){res.writeHead(404).end();return;}
    if(running){res.writeHead(409).end('Another design is running');return;}
    running=true;
    let dir;
    try {
        let body='';
        for await(const chunk of req){body+=chunk;if(body.length>1024)throw Error('Design request too large');}
        const {speed,starts,iterations,initialDesign,volumeSteps=8,useLattice=true}=JSON.parse(body);
        if(typeof useLattice!=="boolean"||!Number.isFinite(speed)||speed<48||speed>64||![1,12].includes(starts)
            ||![8,32,64].includes(volumeSteps)||![0,8000].includes(iterations)||!Array.isArray(initialDesign)||initialDesign.length!==9
            ||initialDesign.some(v=>!Number.isFinite(v)||v<0||v>1))throw Error('Invalid cruise design inputs');
        dir=await mkdtemp(path.join(tmpdir(),'rumoca-trainer-'));
        const settings=['speed='+speed,'starts='+starts,'volumeSteps='+volumeSteps,'iterations='+iterations,'useLattice='+useLattice,'saveHistory='+(iterations>0),
            ...initialDesign.map((v,i)=>'initialDesign['+(i+1)+']='+v)];
        const child=spawn(binary,['-inputPath='+path.dirname(binary),'-override='+settings.join(',')],
            {cwd:dir,stdio:['ignore','pipe','pipe']});
        const cancel=()=>child.kill();res.once('close',cancel);
        let log='';
        child.stdout.on('data',b=>log=(log+b).slice(-4096));child.stderr.on('data',b=>log=(log+b).slice(-4096));
        const timer=setTimeout(cancel,180000);
        try {
            const code=await new Promise((resolve,reject)=>{child.on('error',reject);child.on('close',resolve);});
            if(code!==0)throw Error(log.match(/No feasible candidate[^\n]*/)?.[0]||'Modelica rejected this case; check the starting geometry and mission speed.');
            const csv=await readFile(path.join(dir,'aircraft.csv'));
            res.writeHead(200,{'content-type':'text/csv'}).end(csv);
        }finally{clearTimeout(timer);res.off('close',cancel);}
    }catch(error){if(!res.destroyed)res.writeHead(422).end(error.message);}
    finally{if(dir)await rm(dir,{recursive:true,force:true});running=false;}
});
server.listen(8766,'127.0.0.1',()=>console.log('Modelica aircraft study listening on 127.0.0.1:8766'));
