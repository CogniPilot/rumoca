// The Performance timeline for pages without the harbor HUD: the same main thread bar and the same
// deadline bar for each worker of the page, behind a Timing button.
import widgets from './gui-actions.mjs';
import {createPerformancePanel,performanceHud} from './performance-hud.mjs';

/**
 * Add the panel and its button to the page. `place(button)` puts the Timing button among the
 * page's own controls; without it the button sits in the bottom right corner. `side` is the
 * side of the window the panel opens on. `continuous` says that the page draws every frame, so
 * the time between draws is a frame interval; a page that draws only on change shows none.
 * Pass every draw of the page through the returned `draw(work)`, which runs `work` and reports
 * its time as the main thread bar.
 */
export function mountWorkerTimingPanel(pageName,{place,side='right',continuous=false}={}){
  const style=new URL('./performance-timeline.css',import.meta.url).href;
  if(![...document.styleSheets].some(sheet=>sheet.href===style)){
    const link=document.createElement('link');
    link.rel='stylesheet';link.href=style;
    document.head.append(link);
  }
  const panel=createPerformancePanel(),button=document.createElement('button');
  panel.classList.add('standalone','on-'+side);
  // These pages run their worker tasks on demand. The bars show the latest task, where the
  // harbor's default shows the worst task of the last two seconds.
  panel.querySelector('[data-bar-window]').value='0';
  button.id='performanceInstrument';button.type='button';button.className='timing-toggle';
  button.textContent=widgets.timeline.shortcut;
  button.setAttribute('aria-controls',panel.id);button.setAttribute('aria-expanded','false');
  document.body.append(panel);
  if(place){button.classList.add('in-page');place(button);}
  else document.body.append(button);
  // While the panel is open, worker bars repaint from this clock, since a page may draw only
  // when something changes.
  let repaint;
  const timeline=performanceHud(panel,{
    signal:new AbortController().signal,buttons:[button],mode:pageName,
    state:()=>({running:true}),network:()=>({}),
    onToggle(open){
      clearInterval(repaint);
      repaint=open?setInterval(()=>timeline.tick(performance.now()),200):undefined;
    }
  });
  let previousStart,previousWork;
  return {
    timeline,
    draw(work){
      const startedAt=performance.now();
      if(previousStart!==undefined)timeline.frame({type:'render-gap',startMs:previousStart,endMs:startedAt,
        gapMs:startedAt-previousStart,previousDrawMs:previousWork,onDemand:!continuous});
      try{return work();}
      finally{
        const endedAt=performance.now();
        previousStart=startedAt;previousWork=endedAt-startedAt;
        timeline.render({type:'render-work',startMs:startedAt,endMs:endedAt,durationMs:previousWork,
          stages:[{name:'Scene draw',wallMs:previousWork}]});
      }
    }
  };
}
