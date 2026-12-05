within Rumoca.Tests;
model AprilTagTests "Recognition, orientation, pose and occlusion of a rendered tag36h11 pattern"
  function run
    output Boolean passed;
  protected
    // APRIL Robotics Lab tag36h11 ID 10, including its white quiet zone.
    constant Real marker[10,10]=255*[
      1,1,1,1,1,1,1,1,1,1;
      1,0,0,0,0,0,0,0,0,1;
      1,0,0,0,1,1,0,1,0,1;
      1,0,0,0,1,1,1,1,0,1;
      1,0,1,1,1,0,1,0,0,1;
      1,0,0,1,0,0,0,1,0,1;
      1,0,1,0,1,1,1,0,0,1;
      1,0,0,0,0,1,1,0,0,1;
      1,0,0,0,0,0,0,0,0,1;
      1,1,1,1,1,1,1,1,1,1];
    constant Real side=0.04;
    constant Real intrinsics[4]={60,60,40.5,30.5};
    Real pixels[4800],corners[4,2],rotation[3,3],translation[3],error;
    Integer id,u,v,r,c;
    Boolean valid;
  algorithm
    pixels:=fill(192,4800);
    for turn in 0:3 loop
      for y in 0:39 loop
        for x in 0:39 loop
          r:=1+div(y,4);
          c:=1+div(x,4);
          v:=if turn==0 then r else if turn==1 then 11-c else if turn==2 then 11-r else c;
          u:=if turn==0 then c else if turn==1 then r else if turn==2 then 11-c else 11-r;
          pixels[(10+y)*80+21+x]:=marker[v,u];
        end for;
      end for;
      (id,corners):=Vision.AprilTags.DetectTag36h11(pixels,80,86,{10});
      assert(id==10,"AprilTag 10 was not recognized at a right-angle rotation");
      (rotation,translation,error,valid):=Vision.AprilTags.EstimatePose(corners,intrinsics,side);
      assert(valid and error<1e-8 and abs(translation[3]-60*side/31)<1e-8,
        "The front-facing AprilTag did not give the expected depth");
    end for;
    for y in 0:20 loop
      for x in 0:9 loop
        pixels[(10+y)*80+21+x]:=192;
      end for;
    end for;
    (id,corners):=Vision.AprilTags.DetectTag36h11(pixels,80);
    assert(id==-1,"The partially hidden marker should be rejected");
    passed:=true;
  end run;
  final parameter Boolean passed=run();
end AprilTagTests;
