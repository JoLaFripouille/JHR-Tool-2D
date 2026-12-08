[CmdletBinding()]
param([Parameter(Mandatory)][string] $Bundle)
$ErrorActionPreference = 'Stop'

$root = (Resolve-Path -LiteralPath $Bundle).Path
$manifest = [xml](Get-Content -LiteralPath (Join-Path $root 'PackageContents.xml') -Raw)
$runtime = $manifest.ApplicationPackage.Components.RuntimeRequirements
if ($runtime.OS -ne 'Win64' -or $runtime.SeriesMin -ne 'R26.0' -or $runtime.SeriesMax -ne 'R26.0') {
    throw 'Version AutoCAD inattendue.'
}
foreach ($component in $manifest.ApplicationPackage.Components.ComponentEntry) {
    if (-not (Test-Path -LiteralPath (Join-Path $root $component.ModuleName) -PathType Leaf)) {
        throw "Module manquant : $($component.ModuleName)."
    }
}
$windows = Join-Path $root 'Contents/Windows'
$dlls = @(Get-ChildItem -LiteralPath $windows -File -Filter '*.dll' | Select-Object -ExpandProperty Name)
$expected = @('Jhr.Tool2D.dll', 'Jhr.Tool2D.MasqueTraitsCaches.dll', 'Jhr.Tool2D.Isolant.dll', 'Jhr.Tool2D.Pagination.dll', 'JhrEcuillersPreviewPrototype.dll')
if (@(Compare-Object ($dlls | Sort-Object) ($expected | Sort-Object)).Count -ne 0) {
    throw 'Le paquet contient un binaire manquant ou inattendu.'
}
$runtimeFolder = Join-Path $root 'Contents/Runtime'
if (-not (Test-Path -LiteralPath (Join-Path $runtimeFolder 'tools.lsp') -PathType Leaf)) {
    throw 'Le repartiteur du ruban manque dans le paquet.'
}
$scriptFolders = @((Join-Path $root 'Contents/Lisp'), $runtimeFolder)
$scripts = Get-ChildItem -LiteralPath $scriptFolders -Recurse -File -Include '*.lsp', '*.dcl'
$absolute = $scripts | Select-String -Pattern '(?i)OneDrive|[A-Z]:[/\\](Users|Program Files)'
if ($absolute) { throw "Path local dans le paquet : $($absolute[0].Path)." }
$manifestCommands = @(Get-Content -LiteralPath (Join-Path $root 'Contents/commands.json') -Raw | ConvertFrom-Json)
$autoload = Get-Content -LiteralPath (Join-Path $root 'Contents/Lisp/JHR_Tool2D_Autoload.lsp') -Raw
foreach ($command in $manifestCommands) {
    $path = Join-Path $root "Contents/Lisp/$($command.file)"
    foreach ($name in (@($command.command) + @($command.aliases) | Where-Object { $_ })) {
        if ((-not $autoload.Contains('"' + $name + '"')) -or
            (-not (Select-String -LiteralPath $path -Pattern ('(?i)\(defun\s+c:' + [regex]::Escape($name) + '\s|\(defun\s+c:' + [regex]::Escape($name) + '\(')))) {
            throw "Commande introuvable : $name."
        }
    }
}
Write-Host 'Paquet verifie : manifeste, modules, noms de commande et chemins relatifs.'
