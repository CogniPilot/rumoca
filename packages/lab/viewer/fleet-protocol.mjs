import {stateAction,stateVersion} from './fleet-state.mjs';
import {vehicleCatalog} from './vehicle-catalog.mjs';

// Compare the frame format and every registered player schema on the wire.
export const fleetProtocol = [
  stateAction,
  stateVersion,
  ...Object.entries(vehicleCatalog)
    .filter(([,vehicle])=>vehicle.presentation?.schema)
    .map(([id,vehicle])=>id+'@'+vehicle.presentation.schema.revision)
    .sort()
].join(':');
