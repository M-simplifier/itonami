#Requires -Version 7.4
[CmdletBinding()]
param(
    [Parameter(Mandatory)] [string] $Executable,
    [string] $Root = (Join-Path $PSScriptRoot '..')
)
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $false
$exe = (Resolve-Path -LiteralPath $Executable).ProviderPath
$work = [IO.Directory]::CreateTempSubdirectory('itonami-').FullName
$draft = Join-Path $work '夕方の案.json'
$review = Join-Path $work '鐘の渡し.html'
$town = 'examples/bellwater.json'
function Confirm-ItonamiResult([bool] $Pass, [string] $Check) {
    if (!$Pass) { throw "Failed check — $Check" }
}
function Invoke-ItonamiJson {
    $out = & $exe @args
    if ($LASTEXITCODE) { throw "Unexpected CLI failure — $args" }
    return $out | ConvertFrom-Json -Depth 100
}
Push-Location -LiteralPath $Root
try {
    Confirm-ItonamiResult ((& $exe --version) -eq 'itonami 0.1.3.0') 'version'
    Confirm-ItonamiResult ((Invoke-ItonamiJson check $town).people -eq 5) 'resident count'
    Confirm-ItonamiResult ((Invoke-ItonamiJson roster $town --limit 1 --offset 1).items[0].id -eq 'ivo') 'page'
    Confirm-ItonamiResult ((Invoke-ItonamiJson inspect $town ivo).at -eq 'bakery') 'home'
    $reply = Invoke-ItonamiJson find $town 120 --listener ivo --verb ring-bell
    Confirm-ItonamiResult ($reply.items[0].time -eq 26) 'hearing'
    $light = Invoke-ItonamiJson explain $town ivo 38
    Confirm-ItonamiResult ($light.attempt.rule -eq 'light-window' -and $light.recentChain.rule -contains 'ring-bell') 'recorded reads'
    $pair = Invoke-ItonamiJson discover $town 120 pairs
    Confirm-ItonamiResult ($pair.count -eq 3 -and $pair.items[1].time -eq 52) 'first time alone'
    $waited = Invoke-ItonamiJson discover $town 360 blocks
    Confirm-ItonamiResult ($waited.items[0].who -eq 'niko' -and $waited.items[0].count -eq 3) 'repeat refusal'
    $trial = Invoke-ItonamiJson explore $town 120 ivo answer-bell examples/variants.json
    Confirm-ItonamiResult ($trial.variants[1].witness.time -eq 28 -and $null -eq $trial.variants[2].witness) 'answer window'
    $null = Invoke-ItonamiJson apply $town examples/delay.json $draft
    $diff = Invoke-ItonamiJson compare $town 120 $draft
    Confirm-ItonamiResult ($diff.firstDifference.before.time -eq 14 -and $diff.changedLives.Count -eq 5) 'comparison'
    $null = & $exe apply $draft examples/delay.json (Join-Path $work 'bad.json') 2>$null
    Confirm-ItonamiResult ($LASTEXITCODE -ne 0 -and !(Test-Path -LiteralPath (Join-Path $work 'bad.json'))) 'stale edit'
    $null = Invoke-ItonamiJson review $town 120 $review $draft --who ivo --time 38
    $hash = (Get-FileHash -LiteralPath $review).Hash
    $null = & $exe review $draft 120 $review 2>$null
    Confirm-ItonamiResult ($LASTEXITCODE -ne 0 -and (Get-FileHash -LiteralPath $review).Hash -eq $hash) 'existing file'
    $html = [IO.File]::ReadAllText($review)
    $data = [regex]::Match($html, '(?s)<script id="bundle" type="application/json">(.*?)</script>').Groups[1].Value | ConvertFrom-Json -Depth 100
    Confirm-ItonamiResult ($data.focus.who -eq 'ivo' -and $data.focus.time -eq 38 -and $data.comparison.events.rule -contains 'light-late') 'portable review'
    $other = Join-Path $work 'title.html'
    $title = '鐘と</script><em>旗</em>'
    $sample = Get-Content -LiteralPath $town -Raw -Encoding utf8
    $sample.Replace('Bellwater', $title) | & $exe review - 0 $other | Out-Null
    $embedded = [IO.File]::ReadAllText($other)
    $payload = [regex]::Match($embedded, '(?s)<script id="bundle" type="application/json">(.*?)</script>').Groups[1].Value | ConvertFrom-Json -Depth 100
    Confirm-ItonamiResult ($payload.project.title -ceq $title -and !$embedded.Contains('</script><em>')) 'UTF-8 and escaping'
    $glb = 'examples/figure/lantern.glb'
    $wav = 'examples/voice/ferry-answer.wav'
    Confirm-ItonamiResult ((Invoke-ItonamiJson model $glb).vertices -eq 884) 'GLB'
    Confirm-ItonamiResult ((Invoke-ItonamiJson voice $wav).sampleRate -eq 24000) 'PCM'
    $frame = Invoke-ItonamiJson performance examples/figure/lantern.json $glb 0.5 $wav
    Confirm-ItonamiResult ($frame.geometry.triangles -eq 476 -and $frame.voice.sourceSeconds -eq 0.25) 'character frame'
    $rpc = @(
        '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{},"clientInfo":{"name":"smoke","version":"1"}}}'
        '{"jsonrpc":"2.0","method":"notifications/initialized"}'
        '{"jsonrpc":"2.0","id":2,"method":"tools/list"}'
        '{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"discover","arguments":{"kind":"reads","who":"mara"}}}'
        '{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"compare","arguments":{"edits":[{"path":["residents","mara","rules","carry-flour","duration"],"value":26,"was":12}]}}}'
        '{"jsonrpc":"2.0","id":5,"method":"tools/call","params":{"name":"inspect","arguments":{"who":"missing"}}}'
        '{"jsonrpc":"2.0","id":6,"method":"server/discover","params":{"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}}}'
    )
    $results = @($rpc | & $exe mcp $town | ForEach-Object { $_ | ConvertFrom-Json -Depth 100 })
    Confirm-ItonamiResult ($LASTEXITCODE -eq 0 -and $results.Count -eq 6 -and $results[1].result.tools.Count -eq 8) 'stdio'
    Confirm-ItonamiResult ($results[2].result.structuredContent.items[0].time -eq 27 -and $results[3].result.structuredContent.changedLives.Count -eq 5) 'tools'
    Confirm-ItonamiResult ($results[4].result.isError -and $results[5].result.supportedVersions -contains '2026-07-28') 'recovery and discovery'
    Write-Output 'Passed CLI, portable review, character and MCP smoke tests.'
} finally {
    Pop-Location
    foreach ($file in '夕方の案.json','鐘の渡し.html','bad.json','title.html') {
        $path = Join-Path $work $file
        if (Test-Path -LiteralPath $path -PathType Leaf) { Remove-Item -LiteralPath $path }
    }
    [IO.Directory]::Delete($work)
}
