import { Widget } from "@lumino/widgets";

const mimeType = "application/vnd.rumoca.flight-simulator+json";

export function addFlightSimulatorRenderer(registry, baseUrl) {
    const sim = new URL("../../../sim/purdue-airport.html", new URL(baseUrl, window.location.href));
    sim.searchParams.set("system", "f16");
    registry.addFactory({
        mimeTypes: [mimeType],
        safe: true,
        createRenderer: () => new FlightSimulator(sim),
    }, 0);
}

class FlightSimulator extends Widget {
    constructor(sim) {
        super();
        this.sim = sim;
    }

    async renderModel(model) {
        const scenario = document.createElement("select");
        scenario.setAttribute("aria-label", "F-16 starting position");
        scenario.add(new Option("Runway 10", "runway"));
        scenario.add(new Option("Runway 10 ILS final", "ils10"));
        scenario.value = model.data[mimeType]?.start === "ils10" ? "ils10" : "runway";

        const action = document.createElement("button");
        action.type = "button";
        action.className = "jp-mod-styled";
        action.textContent = "Start simulator";
        const open = document.createElement("a");
        open.textContent = "Open in new tab";
        open.target = "_blank";
        open.rel = "noopener noreferrer";
        const controls = document.createElement("div");
        controls.style.cssText = "display:flex;align-items:center;flex-wrap:wrap;gap:8px;margin:8px 0";
        controls.append(scenario, action, open);
        this.node.replaceChildren(controls);

        const syncLink = () => {
            const url = new URL(this.sim);
            if (scenario.value === "ils10") url.searchParams.set("approach", "ils10");
            open.href = url.href;
        };
        syncLink();
        scenario.addEventListener("change", syncLink);
        let frame;
        action.addEventListener("click", () => {
            if (frame) {
                frame.remove();
                frame = undefined;
                scenario.disabled = false;
                action.textContent = "Start simulator";
                return;
            }
            frame = document.createElement("iframe");
            frame.title = "F-16 flight simulator at Purdue Airport";
            frame.src = open.href;
            frame.allow = "autoplay; fullscreen";
            frame.style.cssText = "display:block;width:100%;height:clamp(480px,72vh,800px);border:0";
            this.node.append(frame);
            scenario.disabled = true;
            action.textContent = "Stop simulator";
        });
    }
}
