// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model BoxManifoldTests "Finite box contact, load distribution and wrench balance"
  function check
    import C = Rumoca.Collision;
    input Real depth;
    output Real fullLoad;
  protected
    constant Real axes[3,3]=[1,0,0;0,1,0;0,0,1];
    constant Real halfA[3]={.25,.4,.25},halfB[3]={.6,.55,.2};
    Real center[3],fa[3],ta[3],fb[3],tb[3],v[3],w[3],left[3],right[3];
    Real normal[3],mid[4,3],gaps[4],coverage,r;
    Integer n;
    C.Material m;
  algorithm
    m:=C.Material(k=1e5,d=12,mu=.8);
    center:={0,0,.45-depth};
    (fa,ta,fb,tb):=C.BoxManifold.wrenches(center,zeros(3),zeros(3),zeros(3),
      axes,axes,halfA,halfB,zeros(3),zeros(3),zeros(3),zeros(3),m);
    fullLoad:=fa[3];
    assert(abs(fullLoad-4*m.k*depth)<.01 and max(abs(ta))<1e-9,
      "A supported face has four springs centred on the footprint");
    for side in -1:2:1 loop
      center[1]:=side*halfB[1];
      (fa,ta,fb,tb):=C.BoxManifold.wrenches(center,zeros(3),zeros(3),zeros(3),
        axes,axes,halfA,halfB,zeros(3),zeros(3),zeros(3),zeros(3),m);
      assert(abs(fa[3]-fullLoad/2)<1e-8 and abs(ta[2]-side*.125*fa[3])<1e-8,
        "A half footprint receives half the load through its own centre");
    end for;
    center[1]:=.5;
    v:={.1,-.2,.01};
    w:={-.12,.04,.2};
    (fa,ta,fb,tb):=C.BoxManifold.wrenches(center,zeros(3),zeros(3),zeros(3),
      axes,axes,halfA,halfB,v,zeros(3),w,zeros(3),m);
    assert(max(abs(fa+fb))<1e-9 and max(abs(ta+tb+cross(center,fa)))<1e-9,
      "A sliding contact preserves total force and moment");
    (left,right,fb,tb):=C.BoxManifold.wrenches(zeros(3),center,zeros(3),zeros(3),
      axes,axes,halfB,halfA,zeros(3),v,zeros(3),w,m);
    assert(max(abs(fa-fb))<1e-9 and max(abs(ta-tb))<1e-9,
      "Choosing the opposite reference face preserves the physical reaction");
    r:=sqrt(.5);
    (mid,normal,gaps,n,coverage):=C.BoxManifold.contacts({0,0,.4*r-depth},
      [1,0,0;0,r,r;0,-r,r],[r,r,0;-.5,.5,r;.5,-.5,r],{1,.1,.1},{1,.1,.1},0);
    assert(n==1 and abs(gaps[1]+depth)<1e-9 and abs(normal[3]-1)<1e-9 and
      max(abs(mid[1,:]-{0,0,.2*r-depth/2}))<1e-9,"Skew supporting edges meet at one shared point");
    (mid,normal,gaps,n,coverage):=C.BoxManifold.contacts({0,0,.5},axes,axes,halfA,halfB,0);
    assert(n==0,"Clear boxes have no contact");
  end check;
  output Real load=check(.001+time*.0001);
  annotation(experiment(StopTime=0.1,Interval=0.01));
end BoxManifoldTests;
