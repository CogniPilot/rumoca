// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
package Trampoline "Hobie deck and rail supports in the hull frame, metres"
  constant Real eastBounds[8]={-1.37,.39,-1.475,-1.325,.38,.49,-1.43,.44};
  constant Real northBounds[6]={-.99,.99,-1.075,1.075,.977,-.977};
  constant Integer eastEdges[5,2]=[1,2;3,4;5,6;7,8;7,8];
  constant Integer northEdges[5,2]=[1,2;3,4;3,4;5,4;3,6];
  constant Real deckHeight[5]={.425,.470,.481,.446,.446}
    "Cloth, aft and forward beams, port and starboard rails";
  annotation(Documentation(info="<html>
<p>Reconstruct the five deck supports in hull coordinates using the paired indices in
<code>eastEdges</code> and <code>northEdges</code> to look up bounds in metres. Read
<code>deckHeight</code> in the same order, starting with the cloth, followed by aft
and forward beams, then port and starboard rails.</p>
</html>"));
end Trampoline;
