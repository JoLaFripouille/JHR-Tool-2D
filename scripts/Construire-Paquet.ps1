[CmdletBinding()]
param(
    [string] $AutoCADRoot = (Join-Path $env:ProgramFiles 'Autodesk/AutoCAD 2027'),
    [string] $DotNet = 'dotnet'
)

$ErrorActionPreference = 'Stop'
$project = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).Path
$source = Join-Path $project 'src'
$runtimeSource = Join-Path $source 'runtime'
$manifest = Join-Path $project 'packaging/PackageContents.xml'
$commandsFile = Join-Path $source 'commands.json'
$commands = @(Get-Content -LiteralPath $commandsFile -Raw | ConvertFrom-Json)
$utf8 = [Text.UTF8Encoding]::new($false)
$dispatcher = Join-Path $runtimeSource 'tools.lsp'
if (-not (Test-Path -LiteralPath $dispatcher -PathType Leaf)) {
    throw "Repartiteur du ruban introuvable dans $runtimeSource."
}
$lispModules = @{}
foreach ($module in (Get-ChildItem -LiteralPath (Join-Path $source 'lisp') -Recurse -File -Filter '*.lsp')) {
    if ($lispModules.ContainsKey($module.Name)) { throw "Nom de module AutoLISP en double : $($module.Name)." }
    $lispModules.Add($module.Name, $module.FullName)
}

if ($commands.Count -eq 0) { throw 'Aucune commande a empaqueter.' }
$names = [Collections.Generic.HashSet[string]]::new([StringComparer]::OrdinalIgnoreCase)
foreach ($command in $commands) {
    if ($command.file -notmatch '^[A-Za-z0-9_]+[.]lsp$' -or
        -not $lispModules.ContainsKey($command.file)) {
        throw "Fichier AutoLISP manquant ou invalide pour $($command.command)."
    }
    foreach ($name in (@($command.command) + @($command.aliases) | Where-Object { $_ })) {
        if ($name -notmatch '^[A-Z][A-Z0-9_]*$' -or -not $names.Add($name)) {
            throw "Nom de commande invalide ou en double : $name."
        }
    }
}
foreach ($dll in @('accoremgd.dll', 'acdbmgd.dll', 'acmgd.dll', 'AdWindows.dll')) {
    if (-not (Test-Path -LiteralPath (Join-Path $AutoCADRoot $dll) -PathType Leaf)) {
        throw "Reference AutoCAD 2027 introuvable : $dll. Indiquer -AutoCADRoot."
    }
}
$AutoCADRoot = (Resolve-Path -LiteralPath $AutoCADRoot).Path
$work = Join-Path $project ('build/' + [Guid]::NewGuid().ToString('N'))
$stage = Join-Path $work 'JHR.Tool2D.bundle'
$contents = Join-Path $stage 'Contents'
$lisp = Join-Path $contents 'Lisp'
$binaries = Join-Path $contents 'Windows'
$compiled = Join-Path $work 'compiled'
$dist = Join-Path $project 'dist'
foreach ($folder in @($lisp, $binaries, $compiled, $dist)) {
    New-Item -ItemType Directory -Path $folder -Force | Out-Null
}
Copy-Item -LiteralPath $manifest -Destination (Join-Path $stage 'PackageContents.xml')
Copy-Item -LiteralPath $commandsFile -Destination (Join-Path $contents 'commands.json')
Copy-Item -LiteralPath $runtimeSource -Destination (Join-Path $contents 'Runtime') -Recurse
foreach ($module in $lispModules.Values) {
    Copy-Item -LiteralPath $module -Destination $lisp
}

$autoload = [Collections.Generic.List[string]]::new()
$autoload.Add(';;; Fichier genere depuis commands.json.')
$autoload.Add('(setq *jhr-tool2d:lisp-root* (vl-filename-directory (findfile "JHR_Tool2D_Autoload.lsp")))')
$autoload.Add('(if *jhr-tool2d:lisp-root* (progn')
foreach ($command in $commands) {
    $aliases = (@($command.command) + @($command.aliases) | Where-Object { $_ }) |
        ForEach-Object { '"' + $_ + '"' }
    $autoload.Add(('  (autoload (strcat *jhr-tool2d:lisp-root* "/{0}") ''({1}))' -f $command.file, ($aliases -join ' ')))
}
$autoload.Add('))')
$autoload.Add('(princ)')
[IO.File]::WriteAllLines((Join-Path $lisp 'JHR_Tool2D_Autoload.lsp'), $autoload, $utf8)

$projects = @(
    @{ Project = 'ribbon/Jhr.Tool2D.csproj'; Output = 'Jhr.Tool2D.dll'; Name = 'ribbon' },
    @{ Project = 'masque-traits-caches/Jhr.Tool2D.MasqueTraitsCaches.csproj'; Output = 'Jhr.Tool2D.MasqueTraitsCaches.dll'; Name = 'masque-traits-caches' },
    @{ Project = 'insulation/Jhr.Tool2D.Isolant.csproj'; Output = 'Jhr.Tool2D.Isolant.dll'; Name = 'insulation' },
    @{ Project = 'pagination/Jhr.Tool2D.Pagination.csproj'; Output = 'Jhr.Tool2D.Pagination.dll'; Name = 'pagination' },
    @{ Project = 'apercu-ecuyers/JhrEcuillersPreview.csproj'; Output = 'JhrEcuillersPreviewPrototype.dll'; Name = 'apercu-ecuyers' }
)
foreach ($entry in $projects) {
    $output = Join-Path $compiled $entry.Name
    & $DotNet build (Join-Path $source $entry.Project) -c Release --nologo --output $output "-p:AutoCAD=$AutoCADRoot"
    if ($LASTEXITCODE -ne 0) { throw "Compilation echouee : $($entry.Project)." }
    Copy-Item -LiteralPath (Join-Path $output $entry.Output) -Destination $binaries
}
& (Join-Path $PSScriptRoot 'Verifier-Paquet.ps1') -Bundle $stage

$target = Join-Path $dist 'JHR.Tool2D.bundle'
$backup = Join-Path $work 'Paquet-precedent.bundle'
$resolvedDist = Get-Item -LiteralPath $dist -Force
if ($resolvedDist.FullName -ne $dist -or $resolvedDist.LinkType) { throw 'Le dossier dist est redirige.' }
if (Test-Path -LiteralPath $target) {
    $current = Get-Item -LiteralPath $target -Force
    if ((-not $current.PSIsContainer) -or $current.LinkType -or
        $current.FullName -ne $target) { throw 'Le paquet precedent a un emplacement inattendu.' }
    [IO.Directory]::Move($target, $backup)
}
try {
    $newPackage = Get-Item -LiteralPath $stage
    if ($newPackage.FullName -ne $stage) { throw 'Le paquet de travail a un emplacement inattendu.' }
    [IO.Directory]::Move($stage, $target)
} catch {
    if ((Test-Path -LiteralPath $backup) -and (-not (Test-Path -LiteralPath $target))) {
        [IO.Directory]::Move($backup, $target)
    }
    throw
}
Write-Host "Paquet disponible dans $target"
