import "source-map-support/register";
import * as vsc from 'vscode';
import { PBLanguageClient } from "./ls";

let client: PBLanguageClient;

export async function activate(context: vsc.ExtensionContext) {
	client = new PBLanguageClient(context);

	vsc.workspace.onDidChangeConfiguration(async (e) => {
		if (!e.affectsConfiguration("powerbuilder.languageServer")) return;

		await client.destroy();
		await client.create();
	});
	let restartCommand = vsc.commands.registerCommand("powerbuilder.restartLs", async () => {
		await client.destroy();
		await client.create();
	});
	let setupCommand = vsc.commands.registerCommand("powerbuilder.setupLs", async () => {
		await client.destroy();
		await client.setupExecutable();
		await client.create();
	});

	await client.create();

	context.subscriptions.push(restartCommand, setupCommand, client);
}

export async function deactivate() {
	await client?.destroy();
}