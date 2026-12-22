import {hobiePresentation,sloopPresentation,dronePresentation,subPresentation,
  motorboatPresentation,whalerPresentation} from './vehicle-presentation.mjs';
import {microduckPresentation} from './microduck-presentation.mjs';
import {vehicleSpecs} from './vehicle-specs.mjs';

const presentations=Object.freeze(Object.assign(Object.create(null),{hobie:hobiePresentation,motorboat:motorboatPresentation,whaler:whalerPresentation,sloop:sloopPresentation,drone:dronePresentation,sub:subPresentation,microduck:microduckPresentation}));

export const vehicleCatalog=Object.freeze(Object.assign(Object.create(null),
  Object.fromEntries(vehicleSpecs.map(spec=>[spec.id,Object.freeze({
    ...spec,...(presentations[spec.id]?{presentation:presentations[spec.id]}:{}),
  })])),
));

export const oceanVehicles=Object.freeze(Object.values(vehicleCatalog).filter(vehicle=>vehicle.world==='ocean'));

export function vehicleForRole(role,isHobie=true){
  return vehicleCatalog[role==='boat'?(isHobie?'hobie':'sloop'):role];
}
