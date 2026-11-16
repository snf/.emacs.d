window.__scriptInjected=true;

(async () => {
 if (location.protocol !== 'webkit-pdfjs-viewer:') {window.addEventListener('message',e=>{if(e.data.pdfTest)window.__pdfTest=e.data.pdfTest;}); return;}
 if (document.readyState==='loading') await new Promise(r=>document.addEventListener('DOMContentLoaded',r,{once:true}));
 const sleep = ms => new Promise(r=>setTimeout(r,ms));
 const v=document.getElementById('viewerContainer');
 const results={installed:!!window.__emacsPDFControls};
 const report=()=>parent.postMessage({pdfTest:results},'*');
 for(let i=0;i<100 && v.scrollHeight<v.clientHeight*3;i++) await sleep(50);
 PDFViewerApplication.pdfViewer.currentScaleValue='2';
 for(let i=0;i<100 && v.scrollWidth<=v.clientWidth;i++) await sleep(50);
 v.scrollTop=0; v.scrollLeft=0;
 for(const [key, axis, moves] of [['ArrowDown','scrollTop',true],['ArrowUp','scrollTop',false],
                                 ['ArrowRight','scrollLeft',true],['ArrowLeft','scrollLeft',false]]) {
   v.dispatchEvent(new KeyboardEvent('keydown',{key,bubbles:true,cancelable:true}));
   await sleep(50); results['native'+key]=moves ? v[axis]>0 : v[axis]===0;
 }
 v.scrollTop=0;
 v.dispatchEvent(new KeyboardEvent('keydown',{key:'PageDown',bubbles:true,cancelable:true}));
 await sleep(100); results.nativePageDown=v.scrollTop>0;
 v.dispatchEvent(new KeyboardEvent('keydown',{key:'PageUp',bubbles:true,cancelable:true}));
 await sleep(100); results.nativePageUp=v.scrollTop===0; report();
 window.addEventListener('message',async e=>{
   if(e.data.test==='arrow-state') {
     const key=e.data.key;
     const axis=(key==='Down'||key==='Up')?'scrollTop':'scrollLeft';
     results['emacsArrow'+key]=(key==='Down'||key==='Right') ? v[axis]>0 : v[axis]===0;
     report();
   }
   if(e.data.test==='down') {results.emacsPageDown=v.scrollTop>0; report();}
   if(e.data.test==='auto') {
     results.emacsPageUp=v.scrollTop===0;
     v.dispatchEvent(new PointerEvent('pointerdown',{button:1,clientX:200,clientY:200,bubbles:true,cancelable:true}));
     results.markerVisible=!!document.querySelector('[data-emacs-pdf-autoscroll]');
     v.dispatchEvent(new PointerEvent('pointermove',{clientX:200,clientY:330,bubbles:true}));
     await sleep(400); results.middleScroll=v.scrollTop>100;
     v.dispatchEvent(new PointerEvent('pointerdown',{button:0,clientX:200,clientY:330,bubbles:true,cancelable:true}));
     const stopped=v.scrollTop; await sleep(200);
     results.clickStops=v.scrollTop===stopped && !document.querySelector('[data-emacs-pdf-autoscroll]');
     v.dispatchEvent(new PointerEvent('pointerdown',{button:1,clientX:200,clientY:200,bubbles:true,cancelable:true}));
     v.dispatchEvent(new KeyboardEvent('keydown',{key:'Escape',bubbles:true}));
     results.escapeStops=!document.querySelector('[data-emacs-pdf-autoscroll]');
     report();
   }
 });
})();
