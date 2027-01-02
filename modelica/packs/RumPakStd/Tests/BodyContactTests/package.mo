within RumPakStd.Tests;
package BodyContactTests "Contact between a Defender and other vehicles' body rows"
  import Defender = RumPakStd.Entities.Defender110;
  constant Real pi = Modelica.Constants.pi;
  constant Real halfLength(unit="m") = 4.758/2 "The Defender's body half length";
  constant Real halfWidth(unit="m") = 1.996/2 "The Defender's body half width";

  model Car "A Defender on level ground that is told of two other vehicles"
    extends Rumoca.Simulation.Robotics.Scenario(
      redeclare model PlatformType = Defender.System(drive=drive, initialState=initialState, final nBodies=2, bodies=others, bodyId=id));
    parameter Real initialState[21] = zeros(21) "East, north and heading first";
    parameter Real id = 1 "No other vehicle in a test has it";
    input Real drive = 0;
    input Real others[2,8] = zeros(2,8) "The other vehicles' body rows";
    output Real body[8] = system.body;
    output Real east(unit="m") = system.plant.chassisENU[1];
    output Real north(unit="m") = system.plant.chassisENU[2];
    output Real speed(unit="m/s") = system.plant.state[4];
  end Car;

  model Contract "A system states no body and receives none unless it says so"
    extends Rumoca.Simulation.Robotics.Scenario;
  equation
    assert(system.nBodies == 0 and size(system.bodies, 1) == 0, "A system receives no bodies by default");
    assert(max(abs(system.body)) == 0, "A system with no solid states a row of zero extent");
  end Contract;

  model DefenderRow "The Defender states its own box"
    Car car(initialState=cat(1, {3, 4, 0}, zeros(18)));
  equation
    assert(car.body[1] == 3 and car.body[2] == 4, "The row is centred on the body");
    assert(car.body[4] == halfLength and car.body[5] == halfWidth, "with the Defender's half length and half width");
    assert(abs(car.body[7] - pi/2) < 1e-15, "and, heading north, its long axis points north");
    assert(car.body[8] == 1, "The row ends with the vehicle's id");
  end DefenderRow;

  model EmptyRows "Rows of zero extent are no body, wherever the vehicle is"
    Car told(drive=1, initialState=cat(1, {0, -10, 0}, zeros(18))) "Its two rows are empty";
    Rumoca.Simulation.Robotics.Scenario untold(
      redeclare model PlatformType = Defender.System(drive=1, initialState=cat(1, {0, -10, 0}, zeros(18)))) "Receives no rows at all";
    Real northUntold(unit="m") = untold.system.sites[1,2] "A front wheel of the vehicle that receives no rows";
    Real northTold(unit="m") = told.system.sites[1,2];
  equation
    // Both drive north over the origin, where an empty row would be a point if it were a box.
    assert(northTold == northUntold, "Empty rows change nothing");
    when time >= 4 then
      assert(told.north > 5, "The vehicle has crossed the origin");
    end when;
    annotation(experiment(StopTime=4.5));
  end EmptyRows;

  model HalfShare "A vehicle moves out of another by half the overlap in one step"
    constant Real overlap(unit="m") = 0.4;
    Car car(others={{0, 2*halfLength - overlap, 0, halfLength, halfWidth, 1, pi/2, 9}, zeros(8)}) "Parked at the origin, facing north";
  equation
    // The other vehicle's rear is 0.4 m inside this one's nose. The first step is the state before the first sample.
    assert(time >= 0.02 or abs(car.north + overlap/2) < 1e-12, "The first step moves it back by half the overlap, not all of it");
    assert(car.speed == 0, "A vehicle at rest is moved, not given speed");
    annotation(experiment(StopTime=0.1));
  end HalfShare;

  model ParkedBody "A Defender driven at a parked vehicle stops against it"
    constant Real parkedRear(unit="m") = 20 - halfLength;
    Car car(drive=1, others={zeros(8), {0, 20, 0, halfLength, halfWidth, 1, pi/2, 9}});
    Real gap(unit="m") = parkedRear - (car.north + halfLength) "Positive while clear of the parked vehicle";
  equation
    // It arrives at 10.7 m/s, which is 0.21 m a step. The parked vehicle is a fixed row here, so it never
    // gives way: the overlap is halved each step and the speed into it is removed.
    assert(gap > -0.06, "It is never deeper in than a fraction of one step's travel");
    when time >= 6 then
      assert(abs(gap) < 0.002, "Full throttle holds it against the parked vehicle");
      assert(car.speed == 0, "The speed that would carry it in is removed");
    end when;
    annotation(experiment(StopTime=6.5));
  end ParkedBody;

  model HeadOn "Two Defenders driven at each other stop nose to nose and neither passes"
    Car south(drive=1, initialState=cat(1, {0, -20, 0}, zeros(18)), others={north.body, zeros(8)});
    Car north(id=2, drive=1, initialState=cat(1, {0, 20, pi}, zeros(18)), others={zeros(8), south.body});
    Real gap(unit="m") = (north.north - halfLength) - (south.north + halfLength) "Positive while apart";
  equation
    // They close at 22.7 m/s, which is 0.45 m a step, and each reads the other's pose of the step before.
    assert(gap > -0.25, "They are never deeper in each other than about half a step of closing");
    assert(south.north < north.north, "Neither passes the other");
    when time >= 5 then
      assert(abs(gap) < 0.002, "They rest nose to nose");
      assert(south.speed == 0 and north.speed == 0, "Both are stopped");
    end when;
    annotation(experiment(StopTime=5.5));
  end HeadOn;

  model LinedUp "Two parked vehicles on one line, overlapping by more than their width, part along that line"
    Car south(initialState=cat(1, {0, -1, 0}, zeros(18)), others={north.body, zeros(8)});
    Car north(id=2, initialState=cat(1, {0, 1, 0}, zeros(18)), others={zeros(8), south.body});
    Real gap(unit="m") = (north.north - halfLength) - (south.north + halfLength) "Positive while apart";
  equation
    // Their centres do not differ to the east, where the overlap is smallest, so east cannot say who goes which
    // way. North can: each is on its own side.
    assert(abs(south.east) < 1e-12 and abs(north.east) < 1e-12, "Neither slides sideways");
    assert(abs(gap) < 1e-9, "The first step parts them exactly, half each");
    assert(south.speed == 0 and north.speed == 0, "They are moved, not given speed");
    annotation(experiment(StopTime=1));
  end LinedUp;

  model SameSpot "Two vehicles at exactly the same place part by their order, along their length"
    Car first(others={second.body, zeros(8)});
    Car second(id=2, others={zeros(8), first.body});
    Real gap(unit="m") = (second.north - halfLength) - (first.north + halfLength) "Positive while apart";
  equation
    // No axis parts them. The one with the lower id backs out and the other goes forward, half the length each.
    assert(abs(first.east) < 1e-12 and abs(second.east) < 1e-12, "Neither slides sideways");
    assert(abs(first.north + halfLength) < 1e-9 and abs(second.north - halfLength) < 1e-9, "The first step parts them exactly");
    assert(abs(gap) < 1e-9, "and they stay where it put them");
    annotation(experiment(StopTime=1));
  end SameSpot;

  model FacingSameSpot "Two vehicles at the same place and facing each other still part, along the first one's length"
    Car first(others={second.body, zeros(8)}) "Heading north";
    Car second(id=2, initialState=cat(1, {0, 0, pi}, zeros(18)), others={zeros(8), first.body}) "Heading south";
    Real gap(unit="m") = (second.north - halfLength) - (first.north + halfLength) "Positive while apart";
  equation
    // The lower id backs out along its own length, south. The other is moved along that same line, north,
    // though north is behind it.
    assert(abs(first.east) < 1e-9 and abs(second.east) < 1e-9, "Neither slides sideways");
    assert(abs(first.north + halfLength) < 1e-9 and abs(second.north - halfLength) < 1e-9, "The first step parts them, one each way");
    assert(abs(gap) < 1e-9, "and they stay where it put them");
    annotation(experiment(StopTime=1));
  end FacingSameSpot;

  model SharedId "Two vehicles with the same id are refused: nothing would tell them apart"
    Car first(others={second.body, zeros(8)});
    Car second(others={zeros(8), first.body}) "Left at the same id as the first";
    annotation(experiment(StopTime=0.1));
  end SharedId;

  model WallAndBody "A vehicle pressed toward a wall by another vehicle stays out of the wall"
    extends Rumoca.Simulation.Robotics.Scenario(
      redeclare model Environment = RumPakStd.Worlds.City.World,
      redeclare model PlatformType = Defender.System(drive=1, initialState=cat(1, {20, 6}, zeros(19)), final nBodies=1,
        bodies={{20, Layout.frontageOffset - 3*halfLength + 0.5, 0, halfLength, halfWidth, 1, pi/2, 9}}));
    import Layout = RumPakStd.Worlds.City.Layout;
    Real nose(unit="m") = system.plant.chassisENU[2] + halfLength "Front of the body, heading north";
  equation
    // As CityWall, starting 6 m north, with a vehicle fixed behind it whose nose is 0.5 m inside its tail once it
    // stands at the wall. That vehicle pushes it north every step, and the wall has the last word.
    assert(nose <= Layout.frontageOffset + 1e-9, "The body never enters the block");
    when time >= 4 then
      assert(abs(nose - Layout.frontageOffset) < 1e-9, "It stands against the wall, not pushed into it");
      // 0.4986 m, not 0.5: full throttle moves it 1.4 mm toward the wall each step before the solids act.
      assert(system.plant.bodyDepth > 0.49, "while the vehicle behind is still half a metre inside its tail");
    end when;
    annotation(experiment(StopTime=4.5));
  end WallAndBody;
  annotation(Documentation(info="<html>
<p>The empty-row case checks that zero extents contribute no contact. The equal-share case
divides overlap equally. The shared-identifier case deliberately exercises an assertion, so
treat it separately from ordinary passing examples.</p>
</html>"));
end BodyContactTests;
