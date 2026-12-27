param([Parameter(Mandatory = $true)][string]$ParserTests)

$ErrorActionPreference = 'Stop'
$documents = @(& $ParserTests --json)
if ($LASTEXITCODE -ne 0) {
    throw "Parser regression tests failed with exit code $LASTEXITCODE"
}
if ($documents.Count -eq 0) {
    throw 'No JSON regression documents were produced'
}
foreach ($document in $documents) {
    $null = ConvertFrom-Json -InputObject $document -ErrorAction Stop
}
Write-Output "Validated $($documents.Count) JSON documents"
