using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Http.HttpResults;
using Microsoft.AspNetCore.Routing;
using System;
using System.IO;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal static class AgentConnectionEndpoints
{
    public static void MapConnections(this WebApplication app)
    {
        app.MapGet("/connections", (CancellationToken _) => TypedResults.Content(Page, "text/html; charset=utf-8"))
            .ExcludeFromDescription();

        var group = app.MapGroup("/api/connections");

        group.MapGet(
            "/",
            (IAgentConnections connections, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();
                return TypedResults.Ok(connections.List());
            }).WithSummary("List saved worker and model provider profiles");

        group.MapGet(
            "/{id:guid}",
            Results<Ok<AgentConnectionResponse>, NotFound> (
            Guid id, IAgentConnections connections, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();
                return connections.Find(id) is { } profile ? TypedResults.Ok(profile) : TypedResults.NotFound();
            }).WithSummary("Read saved connection settings without credentials");

        group.MapPost(
            "/",
            Results<Created<AgentConnectionResponse>, ProblemHttpResult> (
            AgentConnectionRequest request, IAgentConnections connections, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                try
                {
                    var profile = connections.Save(null, request);
                    return TypedResults.Created($"/api/connections/{profile.Id}", profile);
                }
                catch (ArgumentException error) 
                {
                    return Invalid(error);
                }
                catch (IOException) 
                {
                    return StorageFailure();
                }
            }).WithSummary("Save a connection profile without testing it");

        group.MapPut(
            "/{id:guid}",
            Results<Ok<AgentConnectionResponse>, NotFound, ProblemHttpResult> (
            Guid id, AgentConnectionRequest request, IAgentConnections connections, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                try
                {
                    return
                        connections.Find(id) is null
                        ?
                        TypedResults.NotFound()
                        :
                        TypedResults.Ok(connections.Save(id, request));
                }
                catch (ArgumentException error) 
                {
                    return Invalid(error);
                }
                catch (IOException) 
                {
                    return StorageFailure();
                }
            }).WithSummary("Update a saved connection profile");

        group.MapPost(
            "/test",
            async Task<Results<Ok<AgentConnectionTestResponse>, ProblemHttpResult>> (
            Guid? id, AgentConnectionRequest request, IAgentConnections connections, CancellationToken token) =>
            {
                try 
                {
                    return TypedResults.Ok(await connections.TestAsync(id, request, token));
                }
                catch (ArgumentException error) 
                {
                    return Invalid(error);
                }
                catch (IOException) 
                {
                    return StorageFailure();
                }
            }).WithSummary("Test saved or unsaved connection settings without starting a session");
    }

    private static ProblemHttpResult Invalid(ArgumentException error) =>
        TypedResults.Problem(title: "Invalid connection settings.", detail: error.Message, statusCode: 400);

    private static ProblemHttpResult StorageFailure() =>
        TypedResults.Problem(
            title: "Could not read or write the connection profile or its credential.",
            statusCode: 500);

    private static readonly string Page =
        $$$"""
        <!doctype html>
        <html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width">
        <title>Pine Connections</title>
        <style>
        body{max-width:48rem;margin:2rem auto;padding:0 1rem;font:1rem system-ui}label{display:block;margin:.5rem 0}
        input,select{margin-left:.5rem}#result{white-space:pre-wrap;overflow-wrap:anywhere}[hidden]{display:none}
        </style>
        <p><a href="/">Sessions</a></p><h1>Connections</h1>
        <button id="ssh">SSH workers</button> <button id="model">Model providers</button>
        <p><label>Profile <select id="profiles"></select></label></p>
        <form id="form">
          <label>Name <input id="name" required></label>
          <label id="endpoint-choice" hidden>Known model endpoints
            <select id="known-endpoints" data-openai="{{{AgentModelTarget.DefaultEndpoint}}}"></select>
          </label>
          <label><span id="target-label">Hostname</span> <input id="target" required></label>
          <div id="ssh-fields">
            <label>SSH username <input id="username"></label>
            <label>SSH port <input type="number" id="port" min="1" max="65535" value="22"></label>
            <label>Verified host fingerprint <input id="fingerprint" placeholder="SHA256:..."></label>
          </div>
          <div id="model-fields" hidden>
            <label>Suggested or test model ID <input id="model-id" list="models"></label><datalist id="models"></datalist>
          </div>
          <label>Credential environment variable <input id="credential-environment"></label>
          <label>New password or key <input id="secret" type="password" autocomplete="off"></label>
          <small id="credential-note">Saved secret values are never displayed. Leave blank to keep an existing secret.</small>
          <p><button id="test" type="submit">Test</button> <button id="save" type="submit">Save</button></p>
        </form>
        <pre id="result" aria-live="polite"></pre>
        <button id="trust" type="button" hidden>Use this independently verified fingerprint</button>
        <script>
        const get = id => document.getElementById(id);
        const base = '/api/connections';
        const headers = {'Content-Type':'application/json','X-Pine-Agent':'1'};
        const openAIEndpoint = get('known-endpoints').dataset.openai;
        let kind = 'ssh', profiles = [], fingerprint;
        const statuses = {passed:'Passed',failed:'Failed',changed:'Changed since last test',not_tested:'Not tested',confirmation_required:'Confirmation required'};
        function show(message) { get('result').textContent = message; }
        function modelChoices(ids = []) {
            const choices = new Set(ids);
            if (kind === 'model' && get('target').value.trim().replace(/\/+$/, '') === openAIEndpoint.replace(/\/+$/, ''))
                choices.add('gpt-6.2-sol');
            get('models').replaceChildren(...[...choices].map(id => new Option(id)));
        }
        async function request(url, options) {
            const response = await fetch(url, options);
            const data = await response.json();
            if (!response.ok) throw new Error(data.detail ?? data.title ?? response.statusText);
            return data;
        }
        function display(result) {
            fingerprint = result.fingerprint;
            get('trust').hidden = !fingerprint;
            modelChoices(result.modelIds);
            show(`${statuses[result.status] ?? result.status}: ${result.message}\nStage: ${result.stage}\n${result.testedAt}` +
                (result.testedModelId ? '\nModel: ' + result.testedModelId : '') + (fingerprint ? '\n' + fingerprint : ''));
        }
        function load() {
            const profile = profiles.find(p => p.id === get('profiles').value);
            get('name').value = profile?.name ?? '';
            get('target').value = profile?.target ?? (kind === 'model' ? openAIEndpoint : '');
            syncEndpointChoice();
            get('username').value = profile?.username ?? '';
            get('port').value = profile?.port ?? 22;
            get('fingerprint').value = profile?.fingerprint ?? '';
            get('model-id').value = profile?.modelId ?? '';
            get('credential-environment').value = profile?.credentialEnvironment ?? '';
            get('secret').value = '';
            get('trust').hidden = true; modelChoices();
            if (profile?.lastTest) {
                display(profile.lastTest);
                if (profile.testStatus === 'changed') {
                    get('trust').hidden = true;
                    modelChoices();
                    show('Changed since last test\n' + get('result').textContent);
                }
            } else show('Not tested');
        }
        function choose(value, selected = '') {
            kind = value;
            get('ssh-fields').hidden = kind !== 'ssh'; get('model-fields').hidden = kind !== 'model';
            get('endpoint-choice').hidden = kind !== 'model';
            if (kind === 'model') {
                const endpoints = new Set(profiles.filter(p => p.kind === 'model').map(p => p.target));
                endpoints.delete(openAIEndpoint);
                get('known-endpoints').replaceChildren(
                    new Option(`OpenAI (${openAIEndpoint})`, openAIEndpoint),
                    ...[...endpoints].sort().map(url => new Option(url, url)),
                    new Option('Enter a custom endpoint', ''));
            }
            get('target-label').textContent = kind === 'ssh' ? 'Hostname' : 'Responses API base URL';
            get('profiles').replaceChildren(new Option('New profile', ''),
                ...profiles.filter(p => p.kind === kind).map(p => new Option(p.name, p.id)));
            get('profiles').value = selected; load();
        }
        function syncEndpointChoice() {
            const picker = get('known-endpoints');
            const url = get('target').value.trim();
            picker.value = [...picker.options].some(option => option.value === url) ? url : '';
        }
        get('known-endpoints').onchange = () => {
            const target = get('target');
            const url = get('known-endpoints').value;
            if (!url) {
                target.select();
                return;
            }
            if (target.value !== url) {
                target.value = url;
                modelChoices();
                get('model-id').value = '';
                get('credential-environment').value = '';
                get('secret').value = '';
                show('Test the current settings.');
            }
        };
        get('target').addEventListener('input', () => { syncEndpointChoice(); modelChoices(); });
        get('ssh').onclick = () => choose('ssh');
        get('model').onclick = () => choose('model');
        get('profiles').onchange = load;
        get('trust').onclick = () => {
            get('fingerprint').value = fingerprint; get('trust').hidden = true;
            show('Fingerprint entered. Test again before saving if you want to verify login.');
        };
        get('form').addEventListener('input', () => {get('trust').hidden = true; show('Test the current settings.');});
        get('form').onsubmit = async event => {
            event.preventDefault();
            const selected = get('profiles').value, test = event.submitter?.id !== 'save';
            const data = {kind, name:get('name').value.trim(), target:get('target').value.trim(),
                credentialEnvironment:get('credential-environment').value.trim() || null, secret:get('secret').value || null};
            if (kind === 'ssh') Object.assign(data, {username:get('username').value.trim(),port:Number(get('port').value),fingerprint:get('fingerprint').value.trim() || null});
            else data.modelId = get('model-id').value.trim() || null;
            const controls = [...get('form').elements, get('ssh'), get('model'), get('profiles')];
            controls.forEach(control => control.disabled = true);
            get('trust').hidden = true;
            show(test ? 'Testing...' : 'Saving...');
            try {
                const url = test ? base + '/test' + (selected ? '?id=' + selected : '') : base + (selected ? '/' + selected : '/');
                const result = await request(url, {method:!test && selected ? 'PUT' : 'POST', headers,body:JSON.stringify(data)});
                if (test) display(result);
                else {
                    profiles = await request(base + '/'); choose(kind, result.id);
                    show('Saved. ' + get('result').textContent);
                }
            } catch (error) { show(error.message); }
            finally { controls.forEach(control => control.disabled = false); }
        };
        request(base + '/').then(result => {profiles = result; choose('ssh');}).catch(error => show(error.message));
        </script></html>
        """;
}
