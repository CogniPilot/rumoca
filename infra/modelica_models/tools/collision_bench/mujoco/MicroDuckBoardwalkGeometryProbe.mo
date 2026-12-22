// SPDX-License-Identifier: Apache-2.0
model MicroDuckBoardwalkGeometryProbe "Independent foot contacts on the authored Ocean boardwalk"
  import Geometry = Rumoca.Collision.TriangulatedDeck;
  import Deck = RumPakStd.Worlds.Outdoor.Ocean.Boardwalk;
  input Real location[2,2] = [6.04390,2.07849;6.18479,2.26319]
    "Horizontal foot locations in the deck frame";
  input Real lift[2] = {0.023,0.023} "Hull center offsets from the measured surface";
  discrete output Boolean supported[2](each start=false,each fixed=true);
  discrete output Real height[2](each start=0,each fixed=true);
  discrete output Real slopeNormal[2,3](each start=0,each fixed=true);
  discrete output Integer facet[2](each start=0,each fixed=true);
  discrete output Real point[6,3](each start=0,each fixed=true);
  discrete output Real normal[6,3](each start=0,each fixed=true);
  discrete output Real gap[6](each start=0,each fixed=true);
  discrete output Integer owner[6](each start=0,each fixed=true);
  discrete output Integer count(start=0,fixed=true);
  discrete output Boolean complete(start=true,fixed=true);
protected
  constant Real box[8,3] = Rumoca.Collision.ConvexPolytope.boxVertices(zeros(3),identity(3),{0.04,0.026,0.025});
  constant Real vertices[16,3] = cat(1,box,box);
  constant Real edgeStart[17] = {3*(i-1)+1 for i in 1:17};
  constant Real firstBoxNeighbors[24] = {2,3,5,1,4,6,4,1,7,3,2,8,6,7,1,5,8,2,8,5,3,7,6,4};
  constant Real neighbor[48] = cat(1,firstBoxNeighbors,firstBoxNeighbors+fill(8,24));
  function evaluate
    input Real location[2,2];
    input Real lift[2];
    input Real vertices[16,3];
    input Real edgeStart[17];
    input Real neighbor[48];
    output Boolean supported[2];
    output Real height[2];
    output Real slopeNormal[2,3];
    output Integer facet[2];
    output Real point[6,3];
    output Real normal[6,3];
    output Real gap[6];
    output Integer owner[6];
    output Integer count;
    output Boolean complete;
  protected
    Boolean found;
    Real z;
    Real faceNormal[3];
    Integer index;
    Real centers[2,3];
  algorithm
    for i in 1:2 loop
      (found,z,faceNormal,index) := Geometry.surface(
        Deck.facets,location[i,:],Deck.gridMinimum,Deck.cellSize,Deck.cells,Deck.cellFirst,Deck.cellFacets);
      supported[i] := found;
      height[i] := z;
      slopeNormal[i,:] := faceNormal;
      facet[i] := index;
      centers[i,:] := {location[i,1],location[i,2],z+lift[i]};
    end for;
    (point,normal,gap,owner,count,complete) := Geometry.contacts(vertices,edgeStart,neighbor,{1,9},{1,2},
      zeros(2,3),[1,0,0,0;1,0,0,0],fill(0.055,2),centers,{identity(3),identity(3)},
      Deck.facets,zeros(3),Deck.gridMinimum,Deck.cellSize,Deck.cells,Deck.cellFirst,Deck.cellFacets,
      Deck.heightRange,Deck.maximumHorizontalNormal,capacity=6,cellPlanes=Deck.cellPlanes);
  end evaluate;
equation
  when sample(0.02,0.02) then
    (supported,height,slopeNormal,facet,point,normal,gap,owner,count,complete) =
      evaluate(location,lift,vertices,edgeStart,neighbor);
  end when;
end MicroDuckBoardwalkGeometryProbe;
