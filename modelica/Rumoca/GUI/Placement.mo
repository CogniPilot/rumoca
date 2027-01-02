// SPDX-License-Identifier: Apache-2.0
within Rumoca.GUI;
package Placement "Select a world, an entity and a starting point from installed components"
  model TagRule "Counts include only the tags in one suggestion clause"
    input Real anyCount, allCount, noneCount, anyHits, allHits, noneHits;
    output Real suggested;
  equation
    suggested = noEvent(if anyCount+allCount+noneCount>0 and (anyCount<=0 or anyHits>0)
      and allHits>=allCount and noneHits<=0 then 1 else 0);
  end TagRule;

  model VariantChoice "Scan declared adapters in order. A negative count means unchecked"
    input Real missing, previous;
    output Real selectVariant, connected;
  equation
    selectVariant = noEvent(if missing>=0 and (previous<0 or missing<previous) then 1 else 0);
    connected = noEvent(if abs(missing)<=0 then 1 else 0);
  end VariantChoice;

  model ServiceStatus "Distinguish an unchecked adapter from one missing declared services"
    input Real hasEntity, missing;
    output Real freeCamera, incomplete, connected;
  equation
    freeCamera = 1-hasEntity;
    incomplete = noEvent(if hasEntity>0 and missing>0 then 1 else 0);
    connected = noEvent(if hasEntity>0 and abs(missing)<=0 then 1 else 0);
  end ServiceStatus;

  model SessionOffer "A specific site requires an exact session. An unbound catalog card may summarize all sites"
    input Real atSite, live, sessions, exact, controlsHere, controlsAnywhere;
    output Real prepared, controls;
  protected
    Real aggregate;
  equation
    aggregate = noEvent(if atSite<=0 and live<=0 and sessions>0 then 1 else 0);
    prepared = max(exact,aggregate);
    controls = max(exact*controlsHere,aggregate*controlsAnywhere);
  end SessionOffer;

  model LaunchChoice "Keep explicit choices. Otherwise prefer controls, then simulation, then suggested sites"
    input Real prepared, controls, live, suggested, requested, traffic;
    output Real active, passive, direct, siteRank, worldRank;
  protected
    Real priority;
  equation
    direct = noEvent(if prepared<=0 and live>0 then 1 else 0);
    active = noEvent(if prepared>0 then controls else direct);
    passive = prepared*(1-active);
    priority = 4*active+2*passive+suggested;
    siteRank = 6*requested+priority;
    worldRank = 3*priority+live+traffic;
  end LaunchChoice;

  model LaunchForm "Actions for the selected placement"
    input Real hasEntity, active, passive, editor, catalogOnly, optimize;
    output Real canBuild, showTuning, showAdvanced, createCharacter, preview;
  equation
    preview = 1-max(active,passive);
    canBuild = hasEntity*(1-preview);
    showTuning = canBuild*optimize;
    showAdvanced = 1-catalogOnly;
    createCharacter = hasEntity*editor;
  end LaunchForm;

  model CharacterEditor "A character needs fitted clothing and the installed studio to edit its appearance"
    input Real hasEntity, character, wardrobe, studio;
    output Real available;
  equation
    available = hasEntity*character*wardrobe*studio;
  end CharacterEditor;

  model LaunchTarget "Prepared sessions take precedence over a dedicated world host"
    input Real catalogOnly, hasEntity, direct, character, wardrobe, studio, formation, seatPrepared;
    output Real host, editor, canMatch;
  protected
    CharacterEditor appearance(hasEntity=hasEntity,character=character,wardrobe=wardrobe,studio=studio);
  equation
    host = (1-catalogOnly)*hasEntity*direct;
    editor = (1-host)*appearance.available;
    canMatch = formation*seatPrepared;
  end LaunchTarget;

  model HostSupply "A catalog can describe an unstaged runtime. Preserve the free camera without a vehicle"
    input Real catalogOnly, optional, installed, emptyHost;
    output Real includeHost, includeDrive;
  protected
    Real supplied;
  equation
    supplied = max(catalogOnly,max(1-optional,installed));
    includeHost = supplied*(1-emptyHost);
    includeDrive = supplied*emptyHost;
  end HostSupply;

  model HostChoice "A preview needs its own adapter. A bound entity must also be public in this installation"
    input Real mapped, hasEntity, previewOnly, adapterInstalled, catalogOnly;
    output Real offered, live, solo;
  equation
    offered = noEvent(if previewOnly>0 then hasEntity*adapterInstalled else max(1-mapped,hasEntity));
    live = offered*(1-catalogOnly);
    solo = previewOnly*offered;
  end HostChoice;

  model HostAccess "Only worlds with externally selected systems offer rooms"
    input Real holdsVessel, solo, emptySelection, emptyPage, vesselSelected, connected;
    input Real packaged;
    output Real rooms, empty, available, selectSystem, selectPack;
  equation
    rooms = (1-holdsVessel)*(1-solo);
    empty = emptySelection*emptyPage;
    available = max(empty,noEvent(if holdsVessel>0 then vesselSelected else connected));
    selectSystem = available*(1-empty)*(1-holdsVessel);
    selectPack = selectSystem*packaged;
  end HostAccess;

  model CatalogLink "Only a unique published legacy alias can stand in for an absent exact ID"
    input Real hasWorld, hasPoint, requested, exact, visible, aliases;
    output Real useAlias, valid;
  equation
    useAlias = noEvent(if exact<=0 and requested>0 and abs(aliases-1)<=0 then 1 else 0);
    valid = hasWorld*hasPoint*max(1-requested,max(visible,useAlias));
  end CatalogLink;

  model Bookmark "Unresolved selections and setup requests return to the library"
    input Real menu, training, hasWorld, requested, resolved;
    output Real library;
  equation
    library = max(max(menu,training),max(1-hasWorld,requested*(1-resolved)));
  end Bookmark;

  model ScenarioExport "Only installed external systems can be redeclared in a saved scenario"
    input Real hasEntity, held, bound, validName, namedSite, defaultSite;
    input Real writing, storedPose, validPose, samePose;
    output Real needEntity, ownsVessel, compatible, place, missingSite, movedSite;
  equation
    needEntity = 1-hasEntity;
    ownsVessel = held*hasEntity;
    compatible = hasEntity*(1-held)*bound*validName;
    // Older files may name a site without recording a pose. A stored pose
    // must still identify the same non-default site in the installed world.
    place = namedSite*(1-defaultSite)*max(writing,storedPose);
    missingSite = place*(1-validPose);
    movedSite = storedPose*(1-place*samePose);
  end ScenarioExport;

  model CameraAccess "The free camera and a walking character use close framing"
    input Real hasEntity, character, firstPerson, rootFrame, rootAnchor, worldAnchor;
    output Real walking, seat, observer;
  equation
    walking = max(1-hasEntity,character);
    seat = firstPerson*rootFrame*rootAnchor;
    observer = hasEntity*worldAnchor;
  end CameraAccess;

  model CameraMenu "Zero-based catalog views, with a fallback eye when there is no authored seat"
    input Real seats, observers, formation, slot;
    output Real count, onboard, seatIndex, overview, sharedView, observerIndex;
  protected
    Real high, firstObserver;
  equation
    high = 1+max(1,seats);
    firstObserver = high+1+formation;
    count = firstObserver+observers;
    onboard = noEvent(if slot>=1 and slot<high then 1 else 0);
    seatIndex = noEvent(if onboard>0 and seats>0 then slot-1 else -1);
    overview = noEvent(if slot>=high and slot<high+1 then 1 else 0);
    sharedView = noEvent(if formation>0 and slot>=high+1 and slot<firstObserver then 1 else 0);
    observerIndex = noEvent(if slot>=firstObserver and slot<count then slot-firstObserver else -1);
  end CameraMenu;

  model SceneServices "Expose only components present in the chosen scene"
    input Real catalog, hasEntity, coreOnly, grid, sessions, editor, character, wardrobe;
    input Real cockpit, audio, tower, instruments;
    output Real showGrid, offerSpawn, showEditor, runSession, openExplorer;
    output Real panelLights, receiver, panel;
  protected
    CharacterEditor appearance(hasEntity=hasEntity,character=character,wardrobe=wardrobe,studio=editor);
  equation
    openExplorer = 1-catalog;
    showGrid = max(openExplorer,grid);
    offerSpawn = openExplorer*(1-coreOnly);
    showEditor = appearance.available;
    runSession = hasEntity*sessions;
    panelLights = hasEntity*cockpit;
    receiver = audio*tower;
    panel = instruments*hasEntity;
  end SceneServices;

  model SpawnSlot "Probe the next position in the pack's ENU spawn lane"
    input Real east, north, stepEast, stepNorth, slot, occupiedEast, occupiedNorth;
    output Real x, y, blocked;
  equation
    x = east+slot*stepEast;
    y = north+slot*stepNorth;
    blocked = noEvent(if (occupiedEast-x)^2+(occupiedNorth-y)^2 < 5^2 then 1 else 0);
  end SpawnSlot;
  annotation(Documentation(info="<html>
<p>An installed entity can have several adapters with different service requirements. Use the
service status to distinguish an unchecked choice from a missing world service before
presenting a launch option.</p>
</html>"));
end Placement;
