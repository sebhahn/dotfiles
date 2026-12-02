import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";

// Hide the animation before "Working"; /spinner toggles it.
export default function (pi: ExtensionAPI) {
	let animated = false;
	const apply = (ctx: ExtensionContext) =>
		ctx.ui.setWorkingIndicator(animated ? undefined : { frames: [] });

	pi.on("session_start", async (_event, ctx) => apply(ctx));

	pi.registerCommand("spinner", {
		description: 'Toggle the animation before "Working"',
		handler: async (_args, ctx) => {
			animated = !animated;
			apply(ctx);
		},
	});
}
