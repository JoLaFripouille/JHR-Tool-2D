[CmdletBinding()]
param(
    [string] $CompilerPath,
    [string] $SigningCommand
)

$ErrorActionPreference = 'Stop'
$projectRoot = Split-Path -Parent $PSScriptRoot
$dist = Join-Path $projectRoot 'dist'
$bundle = Join-Path $dist 'JHR.Tool2D.bundle'
$manifestPath = Join-Path $bundle 'PackageContents.xml'

if (-not (Test-Path -LiteralPath $manifestPath -PathType Leaf)) {
    throw "Bundle introuvable. Préparer d'abord $bundle."
}

$manifest = [System.Xml.XmlDocument]::new()
$manifest.XmlResolver = $null
$manifest.Load($manifestPath)
$appVersion = $manifest.DocumentElement.GetAttribute('AppVersion')
if ($manifest.DocumentElement.get_Name() -ne 'ApplicationPackage' -or
    $appVersion -notmatch '^\d+(\.\d+){1,3}$') {
    throw "ApplicationPackage ou AppVersion invalide dans $manifestPath."
}

$bundlePrefix = [System.IO.Path]::GetFullPath($bundle) + [System.IO.Path]::DirectorySeparatorChar
$components = $manifest.SelectNodes('/ApplicationPackage/Components/ComponentEntry[@ModuleName]')
if ($components.Count -eq 0) {
    throw "Aucun ModuleName trouvé dans $manifestPath."
}
foreach ($component in $components) {
    $moduleName = $component.GetAttribute('ModuleName')
    $modulePath = [System.IO.Path]::GetFullPath((Join-Path $bundle $moduleName))
    if (-not $modulePath.StartsWith($bundlePrefix, [StringComparison]::OrdinalIgnoreCase) -or
        -not (Test-Path -LiteralPath $modulePath -PathType Leaf)) {
        throw "Fichier introuvable dans le bundle pour le ModuleName '$moduleName'."
    }
}

if (-not $CompilerPath) {
    $onPath = Get-Command ISCC.exe -CommandType Application -ErrorAction SilentlyContinue
    if ($onPath) {
        $CompilerPath = $onPath.Source
    } else {
        $programDirectories = @(
            $env:ProgramW6432,
            [Environment]::GetEnvironmentVariable('ProgramFiles(x86)'),
            (Join-Path $env:LOCALAPPDATA 'Programs')
        )
        $candidates = foreach ($programDirectory in $programDirectories) {
            if ($programDirectory) {
                foreach ($compilerVersion in @('Inno Setup 7', 'Inno Setup 6')) {
                    $candidate = Join-Path $programDirectory "$compilerVersion\ISCC.exe"
                    if (Test-Path -LiteralPath $candidate -PathType Leaf) {
                        $candidate
                    }
                }
            }
        }
        $CompilerPath = $candidates | Select-Object -First 1
    }
}
if (-not $CompilerPath -or -not (Test-Path -LiteralPath $CompilerPath -PathType Leaf)) {
    throw 'Compilateur Inno Setup introuvable. Indiquez le chemin de ISCC.exe avec -CompilerPath.'
}

$compilerArguments = @("/DAppVersion=$appVersion")
if ($SigningCommand) {
    if (-not $SigningCommand.Contains('$f')) {
        throw 'La commande de signature doit inclure le marqueur Inno Setup $f.'
    }
    $compilerArguments += '/DSignInstaller', "/SJHRAuthenticode=$SigningCommand"
}
$compilerArguments += (Join-Path $PSScriptRoot 'JHR.Tool2D.iss')
& $CompilerPath @compilerArguments
if ($LASTEXITCODE -ne 0) {
    throw "Inno Setup a renvoyé le code $LASTEXITCODE."
}

$setup = Join-Path $dist "JHR.Tool2D-$appVersion-Autodesk-2027-x64.exe"
Get-Item -LiteralPath $setup
