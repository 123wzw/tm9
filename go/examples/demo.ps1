$ErrorActionPreference = "Stop"

Write-Host "============================================" -ForegroundColor Cyan
Write-Host "UCM Demo - Unison-style Content-Addressed VCS" -ForegroundColor Cyan
Write-Host "============================================" -ForegroundColor Cyan
Write-Host ""

Write-Host "Step 1: Initialize a new UCM repository" -ForegroundColor Yellow
Write-Host "-----------------------------------------"
$demoPath = Join-Path $env:TEMP "ucm-demo"
if (Test-Path $demoPath) { Remove-Item -Recurse -Force $demoPath }
New-Item -ItemType Directory -Force -Path $demoPath | Out-Null
Set-Location $demoPath
ucm init .
Write-Host ""

Write-Host "Step 2: Add Math.u module" -ForegroundColor Yellow
Write-Host "-------------------------"
$examplesPath = Join-Path $PSScriptRoot ".." "examples"
$mathPath = Join-Path $examplesPath "Math.u"
ucm add $mathPath "Add initial Math module"
Write-Host ""

Write-Host "Step 3: Add List.u module" -ForegroundColor Yellow
Write-Host "-------------------------"
$listPath = Join-Path $examplesPath "List.u"
ucm add $listPath "Add List module"
Write-Host ""

Write-Host "Step 4: Demonstrate semantic deduplication" -ForegroundColor Yellow
Write-Host "-------------------------------------------"
Write-Host "Adding Math.u again (same content)..."
ucm add $mathPath "Add Math again (should reuse)"
Write-Host ""

Write-Host "Step 5: Compute semantic hash of Math_renamed.u" -ForegroundColor Yellow
Write-Host "------------------------------------------------"
Write-Host "Math.u hash:"
ucm hash $mathPath
Write-Host ""
Write-Host "Math_renamed.u hash (should be same!):"
$mathRenamedPath = Join-Path $examplesPath "Math_renamed.u"
ucm hash $mathRenamedPath
Write-Host ""

Write-Host "Step 6: Generate dependency graph" -ForegroundColor Yellow
Write-Host "---------------------------------"
$dbPath = Join-Path $demoPath ".ucm" "ucm.db"
if (Test-Path $dbPath) {
    $commitHash = sqlite3 $dbPath "SELECT hash FROM commits ORDER BY rowid DESC LIMIT 1;" 2>$null
    if ($commitHash) {
        Write-Host "Generating DOT graph for commit $commitHash..."
        $dotOutput = ucm history $commitHash
        $dotPath = Join-Path $demoPath "dependency_graph.dot"
        Set-Content -Path $dotPath -Value $dotOutput
        Write-Host "Graph saved to $dotPath"
        Write-Host ""
        Write-Host "To visualize, run:"
        Write-Host "  dot -Tpng dependency_graph.dot > graph.png"
        Write-Host "  dot -Tsvg dependency_graph.dot > graph.svg"
    }
}
Write-Host ""

Write-Host "Step 7: Show AST of Math.u" -ForegroundColor Yellow
Write-Host "--------------------------"
ucm parse $mathPath
Write-Host ""

Write-Host "============================================" -ForegroundColor Cyan
Write-Host "Demo complete!" -ForegroundColor Green
Write-Host "============================================" -ForegroundColor Cyan
Write-Host ""
Write-Host "Key concepts demonstrated:"
Write-Host "  1. Content-addressing: Code is stored by semantic hash"
Write-Host "  2. Deduplication: Same semantics = same hash, no duplicates"
Write-Host "  3. Renaming invariance: Renaming variables doesn't change the hash"
Write-Host "  4. Structural merge: AST-based merging, not text-based"
Write-Host "  5. Dependency graphs: Visualize code relationships with Graphviz"
Write-Host ""
Write-Host "Repository location: $demoPath\.ucm"
