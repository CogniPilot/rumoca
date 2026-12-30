// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model PollenHorizonCheck "CPU regression for the MuJoCo Warp 3.8.1 EPA edge queue"
  import P = PollenConvex;

  function checkFaces "Check vertex order and state on both sides of the storage conversion"
    input Integer top;
    output Real passed;
  protected
    Integer ids[3], unpacked[3], word;
    Real stored;
  algorithm
    assert(top < P.vertexBase and P.vertexPlane == P.vertexBase*P.vertexBase and
      P.stateScale == P.vertexPlane*P.vertexBase and P.validScale == 2*P.stateScale and
      3*P.stateScale < 1048576,
      "The EPA face word must fit in the exact integer range of binary32");
    for state in -1:1 loop
      ids := {top-1,1,top};
      stored := P.faceWord(ids,state);
      word := integer(stored);
      unpacked := P.faceVertices(word);
      assert(div(word,P.stateScale) == state+1 and
        unpacked[1] == top-1 and unpacked[2] == 1 and unpacked[3] == top,
        "A packed EPA face lost its state or ordered vertex IDs");
      assert(mod(word,P.stateScale) == P.faceWord(ids,-1),
        "Deleting a face must retain its ordered vertices");
    end for;
    passed := 1.0;
  end checkFaces;

  function check
    input Integer top;
    output Real passed;
  protected
    Integer initialEdges[25], joined[25], cancelled[25], full[24], removed[25], overflow[25];
  algorithm
    assert(top >= 28 and top <= P.edgeBase,"EPA vertex IDs must fit the edge fields");
    initialEdges := P.horizon(fill(0,24),0,{3,1,top});
    assert(initialEdges[25] == 3 and initialEdges[1] == 2 and
      initialEdges[2] == top-1 and initialEdges[3] == 2048+top-1,
      "Upper ID, zero-based packing or cyclic edge order changed");

    joined := P.horizon(initialEdges[1:24],3,{1,3,2});
    assert(joined[25] == 4 and joined[1] == initialEdges[3] and
      joined[2] == initialEdges[2] and joined[3] == 1026 and joined[4] == 1,
      "The reversed shared edge must be removed by swapping in the last entry");
    cancelled := P.horizon(initialEdges[1:24],3,{top,1,3});
    assert(cancelled[25] == 0,"A reversed face must cancel all three edges");

    full := {i for i in 1:24};
    removed := P.horizon(full,24,{1,2,3});
    assert(removed[25] == 23 and removed[1] == 24 and removed[2] == 1026,
      "A matching edge in a full queue must be removed before testing capacity");
    overflow := P.horizon(full,24,{26,27,28});
    assert(overflow[25] == -1,"EPA overflow must return a failure marker");
    passed := 1.0;
  end check;

  output Real verified = check(P.vertexLimit)*checkFaces(P.vertexLimit);
end PollenHorizonCheck;
