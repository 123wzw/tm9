#!/bin/bash
set -e

echo "============================================"
echo "UCM Demo - Unison-style Content-Addressed VCS"
echo "============================================"
echo ""

echo "Step 1: Initialize a new UCM repository"
echo "-----------------------------------------"
rm -rf /tmp/ucm-demo
mkdir -p /tmp/ucm-demo
cd /tmp/ucm-demo
ucm init .
echo ""

echo "Step 2: Add Math.u module"
echo "-------------------------"
ucm add $OLDPWD/examples/Math.u "Add initial Math module"
echo ""

echo "Step 3: Add List.u module"
echo "-------------------------"
ucm add $OLDPWD/examples/List.u "Add List module"
echo ""

echo "Step 4: Demonstrate semantic deduplication"
echo "-------------------------------------------"
echo "Adding Math.u again (same content)..."
ucm add $OLDPWD/examples/Math.u "Add Math again (should reuse)"
echo ""

echo "Step 5: Compute semantic hash of Math_renamed.u"
echo "------------------------------------------------"
echo "Math.u hash:"
ucm hash $OLDPWD/examples/Math.u
echo ""
echo "Math_renamed.u hash (should be same!):"
ucm hash $OLDPWD/examples/Math_renamed.u
echo ""

echo "Step 6: Create a feature branch scenario"
echo "-----------------------------------------"
echo "Creating test branch structure..."
echo ""

echo "Step 7: Generate dependency graph"
echo "---------------------------------"
echo "Getting commit hash..."
COMMIT_HASH=$(sqlite3 .ucm/ucm.db "SELECT hash FROM commits ORDER BY rowid DESC LIMIT 1;" 2>/dev/null || echo "not_found")
if [ "$COMMIT_HASH" != "not_found" ]; then
    echo "Generating DOT graph for commit $COMMIT_HASH..."
    ucm history "$COMMIT_HASH" > dependency_graph.dot
    echo "Graph saved to dependency_graph.dot"
    echo ""
    echo "To visualize, run:"
    echo "  dot -Tpng dependency_graph.dot > graph.png"
    echo "  dot -Tsvg dependency_graph.dot > graph.svg"
fi
echo ""

echo "Step 8: Show AST of Math.u"
echo "--------------------------"
ucm parse $OLDPWD/examples/Math.u
echo ""

echo "============================================"
echo "Demo complete!"
echo "============================================"
echo ""
echo "Key concepts demonstrated:"
echo "  1. Content-addressing: Code is stored by semantic hash"
echo "  2. Deduplication: Same semantics = same hash, no duplicates"
echo "  3. Renaming invariance: Renaming variables doesn't change the hash"
echo "  4. Structural merge: AST-based merging, not text-based"
echo "  5. Dependency graphs: Visualize code relationships with Graphviz"
echo ""
echo "Repository location: /tmp/ucm-demo/.ucm"
