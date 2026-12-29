// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {bindStock,bindRobotFinish,Tread} from '../../generated/moving-materials.mjs';

export function tread(stock,data,index) {
  const [east,north,up,halfEast,halfNorth,halfUp]=data.solids[index];
  const {dx:alongE,dy:alongN,isPad}=data.path[index];
  const t=Tread({east,north,up,halfEast,halfNorth,halfUp,alongE,alongN,
    pattern:data.finish,pad:Number(isPad),colored:Number(!!stock.blue)});
  t.finishRow=[t.finish,alongE,alongN,halfUp];
  return t;
}

export function coat(material,stock,row) {
  const compile=material.onBeforeCompile;
  const key=material.customProgramCacheKey();
  const attribute=row?'uniform':'attribute';
  material.customProgramCacheKey=()=>key+'-stock-'+attribute;
  material.onBeforeCompile=shader=>{
    compile(shader);
    const uniforms={
      mapleGrain:{value:stock.timber??stock.enamel},
      stairMat:{value:stock.rubber??stock.enamel},
      coatEnamel:{value:stock.enamel},
    };
    if(row)uniforms.finishRow={value:new T.Vector4(...row)};
    bindStock(shader,uniforms);
  };
  return material;
}

// Project the coating in rest coordinates. A moving link carries the finish
// with it and the same authored vertex colors survive all detail levels.
export function robotFinish(material,enamel) {
  const compile=material.onBeforeCompile;
  const key=material.customProgramCacheKey();
  material.customProgramCacheKey=()=>key+'-shell-coating';
  material.onBeforeCompile=shader=>{
    compile(shader);
    bindRobotFinish(shader,enamel);
  };
}
