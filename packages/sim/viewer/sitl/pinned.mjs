// The one ArduPilot build this page trusts without asking: the build CI flies (scripts/check-sitl.mjs).
// The builds list is read only from autopilot_wasm's Pages site, never from the page's address. Visitors
// get this build unless they pick another from that list, which the page then labels as not flown by CI.
// Moving the pin is a deliberate commit, flown by the check before it ships.
export const buildsUrl = 'https://cognipilot.github.io/autopilot_wasm/builds.json';
export const pinnedBuild = {
  id: 'ardupilot-copter-master-2026-12-06',
  sha256: {
    'arducopter.js': 'b6f482953aed4f1ba6d835e1c5efd1a31a79e099e15611b1002c8ba1e5241b1a',
    'arducopter.wasm': 'c200f41f5eac480a0ccc242db346afc810fed0b7883d70470533e35a4ec02d8b',
  },
};
/** The firmwares the RDD2 panel offers, each by the pinned build that the page opens. */
export const firmwareChoices = () => [['ArduPilot', pinnedBuild.id], ['Betaflight', pinnedBetaflight.id], ['PX4', pinnedPx4.id]];
// The Betaflight build the same check flies (to 2 m and down again), under the same rules.
export const pinnedBetaflight = {
  id: 'betaflight-sitl-master-2026-12-06',
  sha256: {
    'betaflight_sitl.js': '4af40168baa9d8ffb29cea0e69bdda89abc562922359c4a8e682c9c16f89edfd',
    'betaflight_sitl.wasm': '9149fcd32ec9441d9b432f76984ea812bad09965910f7fdd68dd1688d8e429fb',
  },
};

// The PX4 build the same check flies (takeoff to its default 2.5 m, hold, land), under the same rules. PX4 boots
// from the startup file its build ships, so the pin covers that file too.
export const pinnedPx4 = {
  id: 'px4-sitl-main-2026-12-06',
  sha256: {
    'px4.js': 'dd09a7199253151597c0ff5ca64aa01b7c5610372586733f2ad830a49560f194',
    'px4.wasm': 'f982fe607737eadab7e55f6592e12aeddac99737b12d68f92c412bd713132638',
    'startup-10016.txt': 'fe4d4b797d79418ec6dfb095e1f66a8b694de157edaab9d9a8beff0e25e206d6',
  },
};
