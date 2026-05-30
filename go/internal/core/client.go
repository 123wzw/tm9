package core

import (
	"bytes"
	"encoding/json"
	"fmt"
	"os/exec"
	"path/filepath"
)

type Client struct {
	CorePath string
	RepoPath string
}

type AddResult struct {
	Success bool   `json:"addSuccess"`
	Hash    string `json:"addHash"`
	Message string `json:"addMessage"`
}

type MergeConflictNode struct {
	BaseName      string `json:"mcnBaseName"`
	BaseHash      string `json:"mcnBaseHash"`
	OptionAName   string `json:"mcnOptionAName"`
	OptionBName   string `json:"mcnOptionBName"`
	ConflictType  string `json:"mcnConflictType"`
}

type MergeResult struct {
	Success       bool               `json:"mergeSuccess"`
	HasConflicts  bool               `json:"mergeHasConflicts"`
	Hash          *string            `json:"mergeHash"`
	Conflicts     []string           `json:"mergeConflicts"`
	ConflictNodes []MergeConflictNode `json:"mergeConflictNodes"`
	Renames       [][]string         `json:"mergeRenames"`
	Message       string             `json:"mergeMessage"`
}

type HistoryResult struct {
	Success bool   `json:"historySuccess"`
	DOT     string `json:"historyDot"`
	Message string `json:"historyMessage"`
}

func NewClient(repoPath string) *Client {
	return &Client{
		CorePath: findCorePath(),
		RepoPath: repoPath,
	}
}

func findCorePath() string {
	exe, err := exec.LookPath("ucm-core")
	if err == nil {
		return exe
	}
	return filepath.Join("..", "haskell", ".stack-work", "install", "bin", "ucm-core")
}

func (c *Client) runCore(args ...string) ([]byte, error) {
	cmd := exec.Command(c.CorePath, args...)
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	err := cmd.Run()
	if err != nil {
		if stderr.Len() > 0 {
			return nil, fmt.Errorf("core error: %s: %w", stderr.String(), err)
		}
		return nil, fmt.Errorf("core execution failed: %w", err)
	}
	return stdout.Bytes(), nil
}

func (c *Client) Init(path string) error {
	_, err := c.runCore("init", path)
	return err
}

func (c *Client) Add(filePath string, message string) (*AddResult, error) {
	output, err := c.runCore("add", c.RepoPath, filePath, message)
	if err != nil {
		return nil, err
	}
	var result AddResult
	if err := json.Unmarshal(output, &result); err != nil {
		return nil, fmt.Errorf("failed to parse add result: %w\nOutput: %s", err, string(output))
	}
	return &result, nil
}

func (c *Client) Merge(branchA, branchB string) (*MergeResult, error) {
	output, err := c.runCore("merge", c.RepoPath, branchA, branchB)
	if err != nil {
		return nil, err
	}
	var result MergeResult
	if err := json.Unmarshal(output, &result); err != nil {
		return nil, fmt.Errorf("failed to parse merge result: %w\nOutput: %s", err, string(output))
	}
	return &result, nil
}

func (c *Client) History(hash string, depth int, maxNodes int) (*HistoryResult, error) {
	output, err := c.runCore("history", c.RepoPath, hash, fmt.Sprintf("%d", depth), fmt.Sprintf("%d", maxNodes))
	if err != nil {
		return nil, err
	}
	var result HistoryResult
	if err := json.Unmarshal(output, &result); err != nil {
		return nil, fmt.Errorf("failed to parse history result: %w\nOutput: %s", err, string(output))
	}
	return &result, nil
}

func (c *Client) HistoryFiltered(hash string, depth int, maxNodes int, since string, until string, branch string) (*HistoryResult, error) {
	output, err := c.runCore("history", c.RepoPath, hash, fmt.Sprintf("%d", depth), fmt.Sprintf("%d", maxNodes), since, until, branch)
	if err != nil {
		return nil, err
	}
	var result HistoryResult
	if err := json.Unmarshal(output, &result); err != nil {
		return nil, fmt.Errorf("failed to parse history result: %w\nOutput: %s", err, string(output))
	}
	return &result, nil
}

func (c *Client) Parse(filePath string) (string, error) {
	output, err := c.runCore("parse", filePath)
	if err != nil {
		return "", err
	}
	return string(output), nil
}

func (c *Client) Hash(filePath string) (string, error) {
	output, err := c.runCore("hash", filePath)
	if err != nil {
		return "", err
	}
	return string(output), nil
}
