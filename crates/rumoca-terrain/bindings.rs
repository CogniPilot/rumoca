// Modelica input and output names define each fixed-size sample adapter.
// Both the build and the consumer expand this list.
terrain_models! { city;
    hangar_section: Hangar.Section(width,height,span,front) -> (count,opening,clear,head,sill,lintel,paneWidth,gauge,lift);
    hangar_structure: Hangar.Structure(depth,span,clearance) -> (rows,spacing,drop,gauge,slab,radius,power);
    garage_slab: ParkingGarage.ContactSlab(length,thickness,grade,index) -> (count,station,rise,run,depth);
    garage_fit: ParkingGarage.Fit(length,span,height) -> (enabled);
    garage_training: ParkingGarage.Training(index) -> (count,height,target,rate);
    garage_estimate: ParkingGarage.Estimate(height,target,rate,a,b,c,d,e,f,k) -> (prediction,nextA,nextB,nextC,nextD,nextE,nextF,nextK);
    garage_plan: ParkingGarage.Plan(length,span,height,prediction) -> (levels,pitch,turn,entry,run,bays,entryLength,entryWidth);
    garage_deck: ParkingGarage.Deck(length,span,levels,pitch,turn,entry,run,entryLength,entryWidth,storey,index,road) -> (count,active,x,y,z,dx,dy,dz,grade);
    garage_edge: ParkingGarage.Edge(length,span,pitch,entry,run,storey,index) -> (count,x,y,z,dx,dy,dz,material);
    garage_bay: ParkingGarage.Bay(length,span,levels,pitch,turn,entry,run,bays,storey,station,side,index) -> (count,material,solid,x,y,z,dx,dy,dz,grade);
    garage_end_frame: ParkingGarage.EndFrame(length,span,pitch,turn,entry,entryWidth,storey,side,index) -> (count,material,solid,x,y,z,dx,dy,dz);
    garage_fixture: ParkingGarage.Fixture(entry,turn,run,levels,storey,pitch,side,index) -> (count,material,x,y,z,dx,dy,dz,grade,angle,radius,candela);
    garage_exposure: ParkingGarage.Exposure(length,span,turn,entry,rise,x,y,z,nz) -> (sky);
    garage_material: ParkingGarage.Material(id) -> (red,green,blue);

    street_marking: StreetProfile.Marking(kind,width,side,adjacent,overlap,junction,station,spanLength,oneway,lanes) ->
        (shoulder,edgeYellow,centerLine,divider,dashYellow,dashStart,dashEnd,lineRadius,lift);
    street_adjacent: StreetProfile.Adjacent(kind,otherKind,width,otherWidth,spacing,cosine,difference) -> (paired,overlap);
    street_dimensions: StreetProfile.Dimensions() ->
        (pavementHeight,curbHeight,curbWidth,walkWidth,slabDepth,parapetWidth,parapetHeight,rampLip);
    street_support: StreetProfile.Support(kind,width,walkWidth,hasGrade,fill,level,ground,pavement,atEnd,fromPrev,toLast) ->
        (halfWidth,keepOut,elevated,selectPier,selectLast,cap,solid,offset,shaftWidth,shaftDepth,shaftTop,
         beamWidth,beamDepth,beamBase,padWidth,padDepth,padBase,padTop,embed);
    road_rail: RoadSurvey.Rail(gap,halfWidth,heightDifference,railWidth) -> (conflict);
    road_plane: RoadSurvey.SupportPlane(run,first,last,firstGround,lastGround,firstMiter,lastMiter,halfWidth,lift,depth)
        -> (along,top,extent,slope,thickness,raised);
    road_mapped_deck: RoadSurvey.MappedDeck(span,station,first,last,current,layer) -> (level);
    road_section: RoadSurvey.Section(kind,oneway,mappedLanes,mappedWidth) -> (lanes,halfWidth);
    road_walk: RoadSurvey.Walk(kind,oneway,ring,leg,leftTag,rightTag) -> (leftWalk,rightWalk,infer,allowMapped);
    road_crosswalk: RoadSurvey.Crosswalk(mapped,cosine,width,crossWidth) -> (setback,halfLength,accepted);
    road_path: RoadSurvey.Path(kind,mappedWidth,oneway,surface,pavement) -> (halfWidth,lift,asphalt,red,green,blue);
    road_steps: RoadSurvey.Steps(length,total,rise,halfWidth,stepCount,grade,handrails) -> (treads,left,right,height,gauge,posts,edge);
    road_tread: RoadSurvey.Tread(low,high,lift,grade,fraction) -> (top,bottom);
    road_ring: RoadSurvey.PedestrianRing(count,perimeter,twiceArea,nearest,farthest) -> (radius);
    road_plaza: RoadSurvey.Plaza(innerRadius,outerRadius,separation,linked,clearance,mapped,pavement) -> (deck,basin,lip,jet,lift);
    road_court: RoadSurvey.SportsCourt(sport,span,width,margin,endMargin,pavement) -> (length,breadth,corner,lift,stripe,red,green,blue);
    facade_detail: FacadeBays.Detail(distance,reach,rank,vertexBytes) -> (enabled);
    mapped_roof: RoofProfile.Mapped(ridge,edge,measured,levels,rise) -> (top,eaves);
    hangar_shell: Hangar.Shell(terminal,span,estimate,variant,red,green,blue) ->
        (height,rise,wallR,wallG,wallB,trimR,trimG,trimB,roofR,roofG,roofB);
    hangar_elevation: Hangar.Elevation(terminal,width,height,span,front) ->
        (bays,clearWidth,clearHeight,leaves,rear,lights,bands,canopy,reach,columns);
    ground_blend: GroundCover.Blend(grass,pale,parking) -> (lawnEdge,pavingEdge);
    ground_texture: GroundCover.Texture(east,south) -> (u,v,r,g,b);
    ground_lawn: GroundCover.Lawn(adjacent,coverage) -> (opacity,lift);
    court_layout: Courthouse.Layout(length,terrace,near) -> (eaves,bays,wallDrop,resolution,ribs);
    court_orders: Courthouse.Orders() -> (count);
    court_member: Courthouse.Member(width,depth,terrace,rise,wallLength,frame,lateral,outward,bottom,a,b,h,copyIndex,dx,dz) ->
        (x,y,z,rx,ry,height);
    court_dome: Courthouse.Dome(parallel,meridian,steps,ribs,taper) -> (x,y,z);
    court_dial: Courthouse.Dial(index) -> (count,angle,dialStart,dialEnd,halfWidth,ink);
    court_finish: Courthouse.Finish(kind) -> (red,green,blue,glass);
    house_windows: HouseWindows(width,depth,eaves,lift,clearHeight) -> (storeys,ground,upperFloor,upperHeight);
    house_pane: HouseWindows.Pane(face,span,columns,index,storey,base,clearHeight,door,doorWidth,entry,entryWidth,seed) ->
        (glazed,x,sill,width,height,red,green,blue,alpha,shade);
    house_dressing: HouseWindows.Dressing(width,height,wall,shade,index,side) -> (count,material,x,y,z,w,h,red,green,blue);
    facade_layout: FacadeLayout(urban,area,height,eaves,district,parcel,blockTint,variation,program) ->
        (style,wallR,wallG,wallB,trimR,trimG,trimB,glassR,glassG,glassB);
    facade_bays: FacadeBays(style,height,rise,span,corners,width,faceHeight) ->
        (roofRise,columns,floors,lobby,upperFloors,shopBays,pairs,mullions,glassMargin,bandGap,doorOffset,thresholdDepth);
    roof_mount: FacadeBays.Mount(height,span,radius,rise,hip) -> (enabled,halfWidth,halfDepth,unitHeight,red,green,blue,inset);
    facade_front: FacadeBays.Front(width,height,outward,along) -> (eligible,score);
    facade_grid: FacadeBays.Grid(east,north,style,columns,floors,pairs,mullions,upperFloors) -> (u0,v0,u1,v1);
    facade_details: FacadeBays.Details(style,width,lobby,variant,paint) -> (canopy,blade,glassBottom,paintR,paintG,paintB,hip);
    interior_training: Interiors.Training(sampleIndex) -> (samples,span,run,target,rate);
    interior_network: Interiors.Network(span,run,target,rate,a,b,c,d,e,f,g,h,k) ->
        (probability,nextA,nextB,nextC,nextD,nextE,nextF,nextG,nextH,nextK);
    interior_stair: Interiors.Staircase(width,depth,wall,upper,clearHeight,index) -> (count,x,y,z,w,d,h,material);
    interior_decor: Interiors.Decor(east,north,x,y,z,door,material,w) -> (finish,offset,radius,power,red,green,blue);
    interior_bay: Interiors.Bay(width,depth,wall,door,opening,side,storeys,level) -> (span,run,origin);
    interior_place: Interiors.Place(span,run,height,side,probability,level,kind,dx,dy,z,w,d,h) ->
        (enabled,across,inward,up,sizeX,sizeY,sizeZ);
    interior_catalog: Interiors.Catalog() -> (count,materials);
    interior_texture: Interiors.Texture(u,v,grain) -> (red,green,blue,nx,ny,nz,roughness);
    interior_trim: Interiors.Trim(width,depth,height,wall,door,opening,lintel,window,glass,head,sill,side,front,index) ->
        (count,material,x,y,z,w,d,h);
    interior_floor: Interiors.Floor(width,depth,wall,i,j) -> (cols,rows,x,y,z,w,d,h,material);
    house_panel: OpenHouse.Solid(width,depth,height,wall,door,opening,lintel,window,glass,head,sill,index,roof) -> (count,x,y,z,w,d,h);
    room_solid: OpenHouse.Furniture(width,depth,height) -> (solid);
    open_house: OpenHouse(streamed,hasStreet,width,depth,eaves,centerE,centerN,approach,sideways,columns,entry) ->
        (enabled,lift,height,thickness,doorWidth,doorHeight,windowCenter,windowWidth,windowHeight,sill);
}

terrain_models! { survey;
    garage_mapped: ParkingGarage.Mapped(length,span,measured,storeys,lowest,highest,street) -> (height,floorLevel,road);
    hangar_access: Hangar.Access(width,apron,taxiway) -> (score,reach);
    hangar_survey: Hangar.Survey(tagged,named,plain,reach,width,area,coverage) -> (program);
    alpine_stand: AlpineSurvey.Stand(east,north,elevation,normalY,normalSouth,red,green,blue,draw,variation,age)
        -> (species,radius,height);
    alpine_basin: AlpineSurvey.Basin(surface,terrain,shore) -> (ground,red,green,blue,roughness,shelter);
    alpine_ridge: AlpineSurvey.Ridge(fraction,halfSize,reach,localZ,remoteZ) -> (distance,height);
    alpine_relief: AlpineSurvey.Relief(middle,west,east,north,south,nw,ne,sw,se,spacing) -> (height,nx,ny,nz);
    landscape_grade: Landscape.Grade(terrain,margin,level,coast,spacing) -> (height);
    inland_water: Landscape.InlandWater(river) -> (lift,speed,shelter,red,green,blue);
    landscape_cover: Landscape.Cover(elevation,normalY,normalSouth,timberline,measured,r,g,b,field,broken,grain) -> (red,green,blue);
    landscape_noise: ValueNoise(x,y,phaseX,phaseY,gain) -> (amplitude);
    landscape_grain: Landscape.Grain(grain,stone,layer,pebble) -> (tone,relief,roughness);
    landscape_normal: Landscape.Normal(west,east,north,south) -> (x,y,z);
    landmark_catalog: Landmark.Catalog() -> (count);
    landmark_match: Landmark.Match(area,item,east,north,osm,wikidata,longitude,latitude,tolerance) -> (accepted);
    landmark_owner: Landmark.Owner(u,v,side) -> (x,y);
    landmark_level: Landmark.Level(requested,coarse,fine,collision) -> (selected);
    suspension_alignment: Suspension.Alignment() -> (area,item,longitude,latitude,road,heading);
    bay_water: Suspension.BayWater() -> (radius,east,north,bend,shelter,red,green,blue,roughness);
    suspension_station: Suspension.Station(index,road) -> (halfCount,station,height,cable,tower,anchor,bent,lighting,suspended,hanger,roadRun,cableRun);
    suspension_members: Suspension.Members() -> (count,tints);
    suspension_point: Suspension.Point(frame,x,y,z,second,station,run,height,slope,cable,rise,tower,anchor,bent,lighting,suspended,hanger) -> (visible,along,across,elevation);
    court_survey: Courthouse.Survey(distance,span) -> (band);
    court_mapped: Courthouse.Mapped(width,depth,area,measured,storeys,roofRise) -> (accepted,height,rise,partArea);
    court_contacts: Courthouse.Contacts(width,depth,height,rise,index) -> (count,halfWidth,halfDepth,bottom,top);
    court_fit: Courthouse.Fit(civic,width,depth,area,holeCount,peak,shoulder,drum,terrace,support) -> (accepted,height,rise);
    river_channel: RiverCrossing.Channel(north,datum,slope,ground) -> (surface,bed,red,green,blue,metallic,roughness,currentEast,currentNorth,bend,shelter);
    river_mapped: RiverCrossing.Mapped(run,sharedPath,mappedWidth,startHeight,endHeight,bed) -> (halfWidth,bays,rise);
    river_station: RiverCrossing.Station(west,northWest,east,northEast,zWest,zMiddle,zEast,station) -> (x,y,z,count);
    bridge_profile: BridgeApproach.Profile(top,run,width,left,center,right,ahead) -> (accepted,landing,depth);
    bridge_bed: BridgeApproach.Bed(ground,top,grade,run,along,reach) -> (elevation);
    river_member: RiverCrossing.Member(index,station,count,side,span,halfWidth,top,water) ->
        (members,material,x,y,z,length,width,height,solid,deckHeight,deckDepth);
    ground_cover: GroundCover(red,green,blue) -> (vegetation,concrete,confidence);
    ground_context: GroundCover.Context(grass,slab,weight,broadGrass,broadSlab,broadWeight,
        farGrass,farSlab,farWeight,lawnBuffer,parking) -> (surface);
    ground_buffer: GroundCover.Buffer(halfRoad,walk,houseHeight,houseWidth,houseDepth,crown,bus,length,curb) ->
        (verge,yard,tree,halfBay,halfLength);
    ground_island: GroundCover.Island(surface,area,perimeter,grassEdges,darkEdges,parking) -> (replacement);
    ground_lot: GroundCover.Lot(cellSize) -> (radius);
    vehicle_pixel: ParkedVehicle.Pixel(red,green,blue) -> (tone,pavement,dark,yellow,luminance);
    vehicle_sampling: ParkedVehicle.Sampling(side,index) ->
        (minPixels,maxPixels,sideGap,endGap,hoodDepth,paintAcross,paintAlong,laneAlong,bodyAcross,bodyAlong,endAlong,border);
    vehicle_roof: ParkedVehicle.Roof(tone,pixels,meters,length,width) -> (accept,bus,bodyLength,bodyWidth,patchWidth,margin);
    vehicle_detection: ParkedVehicle.Detection(bus,roofLength,paved,dark,leftYellow,rightYellow,confidence) ->
        (accept,direction,shift);
    vehicle_road: ParkedVehicle.Road(distanceSquared,halfWidth,alignment,curb,roadLength) -> (exclude,steps);
    vehicle_contrast: ParkedVehicle.Contrast(difference) -> (changed);
    vehicle_curb: ParkedVehicle.Curb(halfWidth,paved,contrast,body,ends,confidence) ->
        (lane,inboard,middle,outboard,offset,accept,bodyLength,bodyWidth,search,inspect);
    vehicle_pair: ParkedVehicle.Pair(busA,busB,dx,dz,yawA,yawB,lengthA,lengthB) -> (inRow,overlap);
    vehicle_appearance: ParkedVehicle.Appearance(bus,variant,red,green,blue) -> (shape,paintRed,paintGreen,paintBlue);
    fleet_gear: VehicleFleet.RunningGear(style) -> (halfWidth,halfLength,axle,radius);
    fleet_body: VehicleFleet.Coachwork(style,level,index) -> (width,y,nose,tail,corner,shade,panes);
    fleet_wheel: VehicleFleet.Wheels(style,level,side,index) -> (segments,offset,height,radius,cy,cz,tread,spoke,spokes);
    fleet_paint: VehicleFleet.Paint(style) -> (red,green,blue);
    fleet_fender: VehicleFleet.Fender(style,level,side,index) -> (steps,innerX,innerY,innerZ,outerX,outerY,outerZ);
    fleet_parts: VehicleFleet.Parts() -> (count);
    fleet_fitting: VehicleFleet.Fitting(style,level,side,limit,kind,surface,across,bias,high,rise,anchor,offset,w,h,d) ->
        (finish,x,y,z,width,height,depth);
    bus_body: ParkedVehicle.BusBody(halfWidth,halfLength) ->
        (skinEnd,frameWidth,frameLength,frameY,frameHeight,bumperWidth,bumperDepth,bumperY,bumperHeight,bumperZ);
    vehicle_chassis: ParkedVehicle.Chassis(track,axle,lf,rf,lr,rr,curb,pavementHeight) -> (across,along,height);
    vehicle_patch: ParkedVehicle.Patch(column,row,luminance,curb,background) -> (u,v,value);
    vehicle_training_scene: ParkedVehicle.TrainingScene(busDraw,lightDraw,asphaltDraw,bodyDraw,shadeDraw,sideDraw,
        shadowDraw,xDraw,yDraw,slopeDraw,obstacleDraw) -> (bus,asphalt,body,shade,side,shadow,dx,dy,slope,obstacle);
    vehicle_training: ParkedVehicle.Training(positive,bus,asphalt,body,shade,side,shadow,dx,dy,slope,obstacle,u,v,choice,noise) ->
        (luminance,randomize);
    vehicle_initial: ParkedVehicle.Initial(iteration,draw) -> (episodes,positive,encoder,decoder);
    vehicle_weight: ParkedVehicle.Weight(value,delta,feature) -> (adjusted);
    sport_evidence: SportsField.Evidence(red,green,blue) -> (track,grass);
    sport_layout: SportsField.Layout(area,length,width,turf,endContrast,sideContrast) ->
        (candidate,accepted,endLow,endHigh,sideLow,sideHigh,radius,band,lanes,margin,lift);
    sport_paint: SportsField.Paint(along,across,length,width,radius,band,lanes,goalLine,touchLine) ->
        (red,green,blue,alpha);
    road_district: RoadSurvey.District(ax,az,bx,bz,cx,cz) -> (column,row);
    road_crown: RoadSurvey.Crown(span,draw) -> (h1,h2,h3,h4,h5,target);
    road_approach: RoadSurvey.Approach(height,neighbor,travel,gradeLimit) -> (abutment,search);
    road_cut: RoadSurvey.Cut(along,across,run,width,step,first,last,terrain) -> (reach,level);
    road_deck: RoadSurvey.Deck(span,station,first,last,gradeLimit,current,w1,w2,w3,w4,w5) -> (level);
    street_profile: StreetProfile(lower,ground,travel,plateau,current,neighbor,edge) -> (deck,active,limited,gradeLimit,passes,threshold);
    street_crossing: StreetProfile.Crossing(topLevel,lowLevel,topKind,lowKind,lowDraped,sine,cosine,topWidth,lowWidth,topEnd,lowEnd) -> (accepted,plateau);
    street_bed: StreetProfile.Bed(kind,step,width,spanLength,along,across) -> (spacing,radius,alpha,weight);
    street_filter: StreetProfile.Filter(center,before1,after1,before2,after2,before3,after3) -> (level);
    street_ease: StreetProfile.Ease(left,middle,right,runLeft,runRight,leftBase,rightBase) -> (smoothed);
    parking_pair: StreetProfile.ParkingPair(busA,busB,curbA,curbB,dx,dz,yawA,yawB) -> (accepted,side,spacing);
    parking_row: StreetProfile.ParkingRow(count,xx,xy,yy,east,north,bus,longest) ->
        (accepted,axisX,axisY,depth,thickness,lift,red,green,blue);
    parking_stalls: StreetProfile.Stalls(bus,spacing) -> (count,pitch);
    street_fixture: StreetProfile.Fixture(kind,road,station,length) -> (side,lamp);
    street_luminaire: StreetProfile.Luminaire(east,north,up,roadE,roadN,kind,road) ->
        (headE,headN,headU,sourceU,red,green,blue,power);
    roof_tiers: RoofTiers(area,cells,returns) -> (candidate,covered,minHeight,maxHeight,binWidth,cellWidth,minPatch,maxLevels);
    roof_level: RoofTiers.Level(samples,nearby,core,separation) -> (accepted);
    roof_mask: RoofTiers.Mask(low,high,above,count) -> (cutoff,occupied);
    facade_storefront: FacadeLayout.Storefront(cinema,letters,wallLength,wallHeight,along,across,pointTenant)
        -> (eligible,score,center,width,height,base,projection);
    facade_marquee: FacadeLayout.Marquee(cinema,width,height,projection,base,index)
        -> (count,x,y,z,dx,dy,dz,r,g,b,emission);
    facade_vestibule: FacadeLayout.Vestibule(cinema,width,base,index)
        -> (count,x,y,z,dx,dy,dz,r,g,b,emission);
    yard_layout: YardLayout(area,height,rise,corners,run,alignment,room,clearance,endpoint) -> (eligible,frontage);
    yard_path: YardLayout.Path(halfWidth,threshold,grade,mailSeed,hedgeSeed) -> (drawWalk,lift,addStep,addMailbox,addHedge,hedgeCount);
    driveway_home: DrivewayLayout.Home(height,span) -> (eligible);
    driveway_layout: DrivewayLayout(alignment,length,distance,endpointMargin,homeDistance,pavedSamples,grade) -> (bumper,run,eligible,paved,drawDrive);
    yard_planting: YardLayout.Planting(variation,sampleSeed) -> (red,green,blue,depth,height,skew);
    survey_join: HorizonLand.SurveyJoin(gap,localHeight,remoteHeight) -> (height,radius);
    corridor: HorizonLand.Corridor(east,north,halfSurvey) -> (includeParcel,column,row,districtEast,districtNorth);
    horizon_ring: HorizonLand.Ring(fraction) -> (distance,collar);
    horizon_relief: HorizonLand.Relief(east,south,distance,edgeHeight,meanHeight,normalX,normalY,normalZ) -> (elevation,nx,ny,nz);
    horizon_land: HorizonLand(east,south,distance,edgeR,edgeG,edgeB,settlement) -> (red,green,blue);
    built_area: GroundCover.BuiltArea(area,height,distance) -> (score);
    street_sound: GroundCover.StreetSound(kind,halfWidth) -> (setback);
    urbanity: GroundCover.Urbanity(built,majorDistance) -> (urban);
    house_crown: OpenHouse.Crown(x,y,width,depth,door,doorWidth,windowCenter,windowWidth,radius) -> (available);
    house_clearance: OpenHouse.Clearance(measured,available) -> (retainTree);
    tree_clearance: TreeCanopy.Clearance(along,across,halfLength,halfWidth,lower,upper,ground,height,radius) -> (overlaps);
    tree_planting: TreeCanopy.Planting(cover,primary,boundary,latitude,elevation,grade,draw,age,kind,form,canopy) -> (lawn,accept,variant,height,radius);
    tree_margin: TreeCanopy.Margin(role,width) -> (buffer,edge);
    tree_growth: TreeCanopy.Growth(form,limb,fork,bud,spray) ->
        (limbs,forks,buds,sprays,joinFraction,tipX,tipY,tipZ,forkX,forkY,forkZ,budX,budY,budZ,
          azimuth,pitch,length,width,light);
    tree_leaf: TreeCanopy.Leaf(u,v,index) -> (alpha,red,green,blue);
    tree_needles: TreeCanopy.Needles(u,v,detail) -> (red,green,blue,alpha);
    activity: StreetActivity(walk,arterial,built,grade,length,speedDraw,positionDraw) -> (eligible,speed,offset);
    activity_prior: StreetActivity.Prior(walker,main,frontage,slope,daytime) -> (target,iterations);
    activity_neuron: StreetActivity.Neuron(walk,arterial,built,grade,daylight,w1,w2,w3,w4,w5,bias,decoder,step) ->
        (signal,n1,n2,n3,n4,n5,nextBias,nextDecoder);
    activity_readout: StreetActivity.Readout(a,b,c,d,bias,target,iteration) -> (probability,step,nextBias);
    activity_context: StreetActivity.Context(nearby,peakGrade,gradeLimit) -> (built,grade);
    activity_section: StreetActivity.Section(halfRoad,curbWidth,walkWidth) ->
        (lane,innerWalk,outerWalk,turn,station,maxGrade,radius,capacity);
    house_bed: OpenHouse.Recess(x,y,width,depth,cellSize,elevation,floorLevel) -> (level);
    house_spawn: OpenHouse.Approach(e,n,up,u,v,offset) -> (east,north,altitude,heading);
    tree_solid: OpenHouse.Tree(radius,height,index) -> (count,z,halfWidth,halfHeight);
    traffic_driver: StreetActivity.Driver(id,speed,draw,length,clearRun) -> (pass,partner,gap,laps,pace,companion);
    traffic_lane: StreetActivity.Corridor(width,alignment,bend,conflict) -> (usable,delay,lateral);
    traffic_vehicle: StreetActivity.KinematicVehicle(station,elapsed,lap,passing,member,gap,pace,passStart,clearRun,lateral,length) -> (stamp,right);
    #[cfg(test)]
    street_progress: StreetView.Progress(seconds,speed,offset,length,sunUp,night,day,threshold) -> (station,active,travel);
    #[cfg(test)]
    street_pose: StreetView.Pose(station,travel,speed,walk,eyeX,eyeY,eyeZ,e0,n0,u0,s0,e1,n1,u1,s1,travel0,travel1,
        prevE,prevN,prevU,prevS,nextE,nextN,nextU,nextS,length,seed) ->
        (x,y,z,qx,qy,qz,qw,phase,walking,visible,odometer,width,height,depth);
    #[cfg(test)]
    walker_look: StreetView.WalkerLook(seed) ->
        (body,outfit,color,hair,brows,hairColor,skin,eyes,denim,shoes,complexion,alternate,jaw);
    #[cfg(test)]
    walker_joint: StreetView.WalkerJoint(channel,phase,walking) -> (qx,qy,qz,qw);
    #[cfg(test)]
    fleet_actor: VehicleFleet.Actor(id,eyeX,eyeY,eyeZ,x,y,z,travel,sunUp) -> (style,level,roll,lights);
    garage_footing: ParkingGarage.Footing(x,y,length,span,entry,entryLength,entryWidth,road,terrain,pad) -> (occupied,ground);
    tree_conifer: TreeCanopy.Conifer(species,form,index,twig) -> (count,level,radius,bearing,drop,
      spread,rise,skirt,sweep,red,green,blue,buds,budOffset,budAngle,budLength,budWidth,budLift,
      shoulder,crest,overhang,underside);
    bridge_flight: Suspension.Approach(side,axis) -> (east,north,height,heading);
    coastal_channel: Suspension.Channel(east,north,axis,regional,localHeight) -> (bed,surface);
    aeroway_profile: Aerodrome.Profile(runway,measuredWidth,span,bearing,firstNumber) ->
        (width,reverseOrder,centerWidth,pavementLift,paintLift,verge);
    runway_marking: Aerodrome.Marking(span,width,declaredLength) -> (detailed,priority,inset);
    runway_stripe: Aerodrome.Stripe(span,width,detailed,index) -> (count,station,offset,length,breadth);
    runway_touchdown: Aerodrome.Touchdown(span,width,detailed,index) -> (count,station,offset,length,breadth);
    runway_extension: Aerodrome.Extension(span,width,index) -> (count,station,offset,length,breadth,angle);
    runway_designator: Aerodrome.Designator(span,width,detailed,column,symbol,index) -> (station,offset,length,breadth,active);
    aeroway_hold: Aerodrome.Hold(width,index) -> (count,station,offset,length,breadth);
    optical_canopy: HorizonLand.OpticalCanopy(green,bias,excess,spread,contrast,coreLight,coreGreen,draw,form,age) ->
        (pitch,jitter,confidence,plant,radius,height);
    rail_section: Railway.Section(gaugeMM,platform,bridge,measuredWidth) ->
        (offset,halfTop,toe,lift,depth,tiePitch,tieHalf,tieWidth,head,railHeight,warning,pierPitch,resolution);
    rail_station: Railway.Station(length,width,height,shelter) ->
        (bays,overhang,rise,hip,awning,projection,panel,letterBand,post);
}
