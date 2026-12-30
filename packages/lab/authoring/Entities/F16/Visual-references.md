# F-16 game presentation

## What the public material supports

| Question | Evidence | Use in Rumoca |
| --- | --- | --- |
| Does the aircraft carry this store? | [Raytheon’s platform list](https://www.rtx.com/raytheon/what-we-do/sea/aim-9x-sidewinder-missile) includes the F-16. A [U.S. Air Force photograph by John Raven](https://www.dvidshub.net/image/5392988/aim-9x-missile-shot) shows a launch under the wing. | Check the size of the silhouette, clearance from the rail, direction of departure and warm, compact light in the backlit frame. One still cannot establish how long the light lasts. |
| Which version does a description cover? | [Air Combat Command](https://www.acc.af.mil/Portals/92/Docs/Fact%20Sheets%20-%202020%20Update/Facts%20Sheets%202022%20Final/AIM-9M9X_final.pdf?timestamp=1689088931189&ver=nO3ST7hxxvp-mnnjP9dUDg%3D%3D#page=1) distinguishes the AIM-9M and AIM-9X and describes further versions. It describes infrared acquisition, proportional navigation and solid propulsion for the X. | Keep the existing game marker and simple direction blend. They do not model a seeker, a live data link or a real guidance system. |
| What does the published range mean? | The [Air Force illustration](https://www.af.mil/News/Art/igphoto/2000420237/) gives a lower bound of ten miles. | The graphic does not give a maximum, a burn duration or a typical time aloft. These quantities cannot be inferred from one another. |
| Can we derive a real probability of a hit? | The [FY2024 test report](https://www.dote.osd.mil/Portals/97/pub/reports/FY2024/navy/2024aim-9x.pdf?ver=aIzoYdb3lq8XsEC3psnKlA%3D%3D#page=3) describes limits on what the trials established and refers to classified assessments. The [FY2025 report](https://www.dote.osd.mil/Portals/97/pub/reports/FY2025/Other/2025Annual-Report.pdf#page=146) provides a program update. | Treat the red cue as game state. No percentage from the scripted game tests estimates real performance. |
| How should the effects differ? | The [Air National Guard environmental assessment](https://www.142wg.ang.af.mil/Portals/38/documents/EIS/EA_for_Deployment_of_Chaff_and_Flares_in_Military_Training_Airspace_%28Phase_1%29r.pdf?ver=ChSWZX6jjRu-KMUIWH_ang%3D%3D#page=13) distinguishes a cloud of reflective fibers from hot flares. | Show brief scattered glints and a separate moving bright ember. A successful diversion ends with a harmless flash at the ember if the two meet. |

## Replay checks

The timings in [ArcadeMotion.mo](../../../../modelica/packs/RumPakStd/Entities/F16/ArcadeMotion.mo) are artistic settings in **simulated seconds**. The flame fades to zero at 6.5 seconds, the last new smoke appears at 7.1 seconds, and an unobstructed flyby ends after 20 seconds. The smoke already in the scene disperses separately. Public sources above do not establish the often repeated precise G, speed, burn time or flight duration estimates. Avoid treating them as validated specifications.

For a visual check, follow an unlocked flyby from the side and then from the cockpit. Watch the plume separate from the rail. Smoke should stay behind when the actor turns. Check that the map marker disappears on retirement. In a replay with a successful flare diversion, the flash must follow the moving ember and leave the aircraft intact. Chaff affects the game acquisition cue. The ordinary flight path leaves the game overlays off.
