package main

import (
	"fmt"
	"os"
	"strings"

	"github.com/fatih/color"
	"github.com/spf13/cobra"
	"ucm/internal/core"
)

var (
	repoPath  string
	verbose   bool
	maxDepth  int
	maxNodes  int
	sinceTime string
	untilTime string
	branch    string
)

var rootCmd = &cobra.Command{
	Use:   "ucm",
	Short: "Unison-style Content-Addressed Code Version Control",
	Long: `ucm is a content-addressed code version control system based on Unison's ideas.
It stores code by AST hash instead of text, enabling semantic diffing and merging.`,
	PersistentPreRun: func(cmd *cobra.Command, args []string) {
		if repoPath == "" {
			repoPath = "."
		}
	},
}

var initCmd = &cobra.Command{
	Use:   "init [path]",
	Short: "Initialize a new UCM repository",
	Long:  "Initialize a new UCM repository in the current or specified directory.",
	Args:  cobra.MaximumNArgs(1),
	Run: func(cmd *cobra.Command, args []string) {
		path := "."
		if len(args) > 0 {
			path = args[0]
		}

		client := core.NewClient(path)
		err := client.Init(path)
		if err != nil {
			printError("Failed to initialize repository: %v", err)
			os.Exit(1)
		}

		green := color.New(color.FgGreen, color.Bold)
		green.Println("✓ UCM repository initialized successfully")
		fmt.Printf("  Location: %s/.ucm\n", path)
		fmt.Println()
		fmt.Println("To add files to the repository, use:")
		fmt.Println("  ucm add <file>")
	},
}

var addCmd = &cobra.Command{
	Use:   "add <file> [message]",
	Short: "Add a code file to the repository (streaming)",
	Long: `Parse a code file using streaming parser, compute semantic hash per function,
and store in the repository. Memory usage is constant regardless of file size.`,
	Args: cobra.MinimumNArgs(1),
	Run: func(cmd *cobra.Command, args []string) {
		filePath := args[0]
		message := "Add file"
		if len(args) > 1 {
			message = strings.Join(args[1:], " ")
		}

		client := core.NewClient(repoPath)
		result, err := client.Add(filePath, message)
		if err != nil {
			printError("Failed to add file: %v", err)
			os.Exit(1)
		}

		if !result.Success {
			printError("Add failed: %s", result.Message)
			os.Exit(1)
		}

		green := color.New(color.FgGreen, color.Bold)
		green.Println("✓ File added successfully (streaming)")
		fmt.Printf("  File:    %s\n", filePath)
		fmt.Printf("  Commit:  %s\n", formatHash(result.Hash))
		fmt.Printf("  Message: %s\n", message)
		fmt.Println()
		fmt.Println("Tip: Streaming mode - memory usage is constant regardless of file size.")
	},
}

var mergeCmd = &cobra.Command{
	Use:   "merge <branchA> <branchB>",
	Short: "Merge two branches using structural merge",
	Long: `Merge two branches using AST-based structural merge.
Detects rename conflicts and provides interactive resolution.
When two branches rename the same function differently (e.g., foo->bar vs foo->baz),
you will be prompted to choose which name to keep.`,
	Args: cobra.ExactArgs(2),
	Run: func(cmd *cobra.Command, args []string) {
		branchA := args[0]
		branchB := args[1]

		client := core.NewClient(repoPath)
		result, err := client.Merge(branchA, branchB)
		if err != nil {
			printError("Failed to merge: %v", err)
			os.Exit(1)
		}

		if !result.Success && !result.HasConflicts {
			printError("Merge failed: %s", result.Message)
			os.Exit(1)
		}

		if result.HasConflicts && len(result.ConflictNodes) > 0 {
			yellow := color.New(color.FgYellow, color.Bold)
			yellow.Println("⚠ Merge completed with conflicts requiring resolution:")
			fmt.Println()

			resolutions := core.ResolveConflictsTUI(result.ConflictNodes)

			if result.Hash != nil {
				green := color.New(color.FgGreen, color.Bold)
				green.Println("✓ Merge completed (with resolutions)")
				fmt.Printf("  Commit: %s\n", formatHash(*result.Hash))
			}

			if len(resolutions) > 0 {
				cyan := color.New(color.FgCyan)
				cyan.Println("  Resolutions applied:")
				for _, r := range resolutions {
					fmt.Printf("    %s\n", resolutionSummary(r))
				}
			}
		} else if result.Success {
			green := color.New(color.FgGreen, color.Bold)
			green.Println("✓ Merge successful")
			if result.Hash != nil {
				fmt.Printf("  Commit: %s\n", formatHash(*result.Hash))
			}
			if len(result.Renames) > 0 {
				yellow := color.New(color.FgYellow)
				yellow.Println("  Renames detected:")
				for _, rename := range result.Renames {
					fmt.Printf("    %s -> %s\n", rename[0], rename[1])
				}
			}
		}

		fmt.Printf("  Message: %s\n", result.Message)
	},
}

func resolutionSummary(r core.ConflictResolution) string {
	switch r.Choice {
	case core.ChoiceA:
		return fmt.Sprintf("Conflict #%d: kept branch A (%s)", r.Index+1, r.CN.OptionAName)
	case core.ChoiceB:
		return fmt.Sprintf("Conflict #%d: kept branch B (%s)", r.Index+1, r.CN.OptionBName)
	case core.ChoiceO:
		return fmt.Sprintf("Conflict #%d: kept original (%s)", r.Index+1, r.CN.BaseName)
	default:
		return fmt.Sprintf("Conflict #%d: unresolved", r.Index+1)
	}
}

var historyCmd = &cobra.Command{
	Use:   "history <hash>",
	Short: "Show dependency graph in Graphviz DOT format",
	Long: `Show the dependency graph for a given hash with bounded traversal.
Supports --depth and --max-nodes flags to limit graph size for large repositories.
Supports --since/--until for time range filtering and --branch for branch filtering.

Examples:
  ucm history abc123                          # Default: depth=3, max-nodes=1000
  ucm history abc123 --depth 5                # Traverse up to 5 levels
  ucm history abc123 --max-nodes 500          # Limit to 500 nodes
  ucm history abc123 --since "2024-01-01"     # Only commits since date
  ucm history abc123 --until "2024-12-31"     # Only commits until date
  ucm history abc123 --branch feature         # Only commits on branch
  ucm history abc123 --since "2024-01-01" --until "2024-06-30" --depth 10`,
	Args: cobra.ExactArgs(1),
	Run: func(cmd *cobra.Command, args []string) {
		hash := args[0]
		client := core.NewClient(repoPath)

		var result *core.HistoryResult
		var err error

		if sinceTime != "" || untilTime != "" || branch != "" {
			result, err = client.HistoryFiltered(hash, maxDepth, maxNodes, sinceTime, untilTime, branch)
		} else {
			result, err = client.History(hash, maxDepth, maxNodes)
		}

		if err != nil {
			printError("Failed to get history: %v", err)
			os.Exit(1)
		}

		if !result.Success {
			printError("History failed: %s", result.Message)
			os.Exit(1)
		}

		fmt.Println(result.DOT)

		if verbose {
			fmt.Println()
			yellow := color.New(color.FgYellow)
			yellow.Printf("// Graph generated with depth=%d, max-nodes=%d\n", maxDepth, maxNodes)
			if sinceTime != "" || untilTime != "" {
				yellow.Printf("// Time filter: since=%s, until=%s\n", sinceTime, untilTime)
			}
			if branch != "" {
				yellow.Printf("// Branch filter: %s\n", branch)
			}
			yellow.Println("// To render this graph:")
			yellow.Println("//   ucm history " + hash + " | dot -Tpng > graph.png")
			yellow.Println("//   ucm history " + hash + " | dot -Tsvg > graph.svg")
		}
	},
}

var parseCmd = &cobra.Command{
	Use:   "parse <file>",
	Short: "Parse a file and print AST",
	Long:  "Parse a code file and print the abstract syntax tree for debugging.",
	Args:  cobra.ExactArgs(1),
	Run: func(cmd *cobra.Command, args []string) {
		filePath := args[0]

		client := core.NewClient(repoPath)
		result, err := client.Parse(filePath)
		if err != nil {
			printError("Failed to parse file: %v", err)
			os.Exit(1)
		}

		fmt.Println(result)
	},
}

var hashCmd = &cobra.Command{
	Use:   "hash <file>",
	Short: "Compute semantic hash of a file",
	Long:  "Compute the semantic hash of a code file without storing it.",
	Args:  cobra.ExactArgs(1),
	Run: func(cmd *cobra.Command, args []string) {
		filePath := args[0]

		client := core.NewClient(repoPath)
		result, err := client.Hash(filePath)
		if err != nil {
			printError("Failed to compute hash: %v", err)
			os.Exit(1)
		}

		fmt.Println(result)
	},
}

func formatHash(hash string) string {
	if len(hash) > 12 {
		return hash[:12] + "..."
	}
	return hash
}

func printError(format string, args ...interface{}) {
	red := color.New(color.FgRed, color.Bold)
	red.Fprintf(os.Stderr, "✗ Error: ")
	fmt.Fprintf(os.Stderr, format+"\n", args...)
}

func init() {
	rootCmd.PersistentFlags().StringVarP(&repoPath, "repo", "C", "", "Repository path (default: current directory)")
	rootCmd.PersistentFlags().BoolVarP(&verbose, "verbose", "v", false, "Enable verbose output")

	historyCmd.Flags().IntVar(&maxDepth, "depth", 3, "Maximum traversal depth for dependency graph")
	historyCmd.Flags().IntVar(&maxNodes, "max-nodes", 1000, "Maximum number of nodes in the graph")
	historyCmd.Flags().StringVar(&sinceTime, "since", "", "Only include commits since this timestamp (ISO 8601)")
	historyCmd.Flags().StringVar(&untilTime, "until", "", "Only include commits until this timestamp (ISO 8601)")
	historyCmd.Flags().StringVar(&branch, "branch", "", "Only include commits from this branch")

	rootCmd.AddCommand(initCmd)
	rootCmd.AddCommand(addCmd)
	rootCmd.AddCommand(mergeCmd)
	rootCmd.AddCommand(historyCmd)
	rootCmd.AddCommand(parseCmd)
	rootCmd.AddCommand(hashCmd)

	rootCmd.SetUsageFunc(func(cmd *cobra.Command) error {
		cyan := color.New(color.FgCyan, color.Bold)
		cyan.Println("UCM - Unison-style Content-Addressed Code Version Control")
		fmt.Println()
		fmt.Println("Usage:")
		fmt.Println("  ucm [command]")
		fmt.Println()
		fmt.Println("Available Commands:")
		fmt.Println("  init       Initialize a new UCM repository")
		fmt.Println("  add        Add a code file to the repository (streaming)")
		fmt.Println("  merge      Merge two branches with interactive conflict resolution")
		fmt.Println("  history    Show dependency graph in DOT format (bounded)")
		fmt.Println("  parse      Parse a file and print AST")
		fmt.Println("  hash       Compute semantic hash of a file")
		fmt.Println()
		fmt.Println("Flags:")
		fmt.Println("  -C, --repo string      Repository path (default: current directory)")
		fmt.Println("  -v, --verbose          Enable verbose output")
		fmt.Println("  -h, --help             Show help for command")
		fmt.Println()
		fmt.Println("History Flags:")
		fmt.Println("  --depth int            Max traversal depth (default: 3)")
		fmt.Println("  --max-nodes int        Max graph nodes (default: 1000)")
		fmt.Println("  --since string         Only commits since timestamp (ISO 8601)")
		fmt.Println("  --until string         Only commits until timestamp (ISO 8601)")
		fmt.Println("  --branch string        Only commits from specified branch")
		fmt.Println()
		fmt.Println("Use \"ucm [command] --help\" for more information about a command.")
		return nil
	})
}

func main() {
	if err := rootCmd.Execute(); err != nil {
		os.Exit(1)
	}
}
