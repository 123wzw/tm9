package core

import (
	"fmt"
	"strings"

	tea "github.com/charmbracelet/bubbletea"
	"github.com/charmbracelet/lipgloss"
)

var (
	titleStyle = lipgloss.NewStyle().
			Bold(true).
			Foreground(lipgloss.Color("#FF6B6B")).
			MarginBottom(1)

	conflictStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#FFA500")).
			Bold(true)

	optionStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#AAAAAA"))

	selectedStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#45B7D1")).
			Bold(true)

	hintStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#666666")).
			Italic(true)

	resolvedStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#4ECDC4"))

	branchAStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#45B7D1"))

	branchBStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#FF6B6B"))

	originalStyle = lipgloss.NewStyle().
			Foreground(lipgloss.Color("#96CEB4"))
)

type ConflictChoice int

const (
	ChoiceA ConflictChoice = iota
	ChoiceB
	ChoiceO
)

type ConflictResolution struct {
	Index  int
	Choice ConflictChoice
	CN     MergeConflictNode
}

type conflictModel struct {
	conflicts    []MergeConflictNode
	current      int
	cursor       int
	resolutions  []ConflictResolution
	quitting     bool
	allResolved  bool
}

func newConflictModel(conflicts []MergeConflictNode) conflictModel {
	return conflictModel{
		conflicts:   conflicts,
		current:     0,
		cursor:      0,
		resolutions: make([]ConflictResolution, 0, len(conflicts)),
	}
}

func (m conflictModel) Init() tea.Cmd {
	return nil
}

func (m conflictModel) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.KeyMsg:
		switch msg.String() {
		case "ctrl+c", "q":
			m.quitting = true
			return m, tea.Quit

		case "up", "k":
			if m.cursor > 0 {
				m.cursor--
			}

		case "down", "j":
			maxCursor := m.maxCursor()
			if m.cursor < maxCursor {
				m.cursor++
			}

		case "enter", " ":
			if m.current < len(m.conflicts) {
				choice := m.cursorToChoice(m.cursor)
				m.resolutions = append(m.resolutions, ConflictResolution{
					Index:  m.current,
					Choice: choice,
					CN:     m.conflicts[m.current],
				})
				m.current++
				m.cursor = 0
				if m.current >= len(m.conflicts) {
					m.allResolved = true
					return m, tea.Quit
				}
			}

		case "a":
			if m.current < len(m.conflicts) {
				m.resolutions = append(m.resolutions, ConflictResolution{
					Index:  m.current,
					Choice: ChoiceA,
					CN:     m.conflicts[m.current],
				})
				m.current++
				m.cursor = 0
				if m.current >= len(m.conflicts) {
					m.allResolved = true
					return m, tea.Quit
				}
			}

		case "b":
			if m.current < len(m.conflicts) {
				m.resolutions = append(m.resolutions, ConflictResolution{
					Index:  m.current,
					Choice: ChoiceB,
					CN:     m.conflicts[m.current],
				})
				m.current++
				m.cursor = 0
				if m.current >= len(m.conflicts) {
					m.allResolved = true
					return m, tea.Quit
				}
			}

		case "o":
			if m.current < len(m.conflicts) && m.conflicts[m.current].BaseName != "" {
				m.resolutions = append(m.resolutions, ConflictResolution{
					Index:  m.current,
					Choice: ChoiceO,
					CN:     m.conflicts[m.current],
				})
				m.current++
				m.cursor = 0
				if m.current >= len(m.conflicts) {
					m.allResolved = true
					return m, tea.Quit
				}
			}
		}
	}
	return m, nil
}

func (m conflictModel) maxCursor() int {
	cn := m.conflicts[m.current]
	if cn.BaseName != "" {
		return 2
	}
	return 1
}

func (m conflictModel) cursorToChoice(cursor int) ConflictChoice {
	switch cursor {
	case 0:
		return ChoiceA
	case 1:
		return ChoiceB
	default:
		return ChoiceO
	}
}

func (m conflictModel) View() string {
	if m.quitting {
		return "\n  Aborted conflict resolution.\n"
	}

	if m.allResolved {
		var sb strings.Builder
		sb.WriteString(resolvedStyle.Render("  ✓ All conflicts resolved:") + "\n\n")
		for _, r := range m.resolutions {
			sb.WriteString(fmt.Sprintf("    %s\n", resolutionString(r)))
		}
		return sb.String()
	}

	var sb strings.Builder

	sb.WriteString(titleStyle.Render("  ⚠ Merge Conflict Resolution") + "\n\n")
	sb.WriteString(fmt.Sprintf("  Conflict %d of %d\n\n", m.current+1, len(m.conflicts)))

	cn := m.conflicts[m.current]

	sb.WriteString(conflictStyle.Render("  ─── Conflict Details ───") + "\n")

	switch cn.ConflictType {
	case "rename":
		sb.WriteString("  Type: Rename conflict\n")
		if cn.BaseName != "" {
			sb.WriteString(fmt.Sprintf("  Original name: %s\n", originalStyle.Render(cn.BaseName)))
		}
		sb.WriteString(fmt.Sprintf("  Branch A renamed to: %s\n", branchAStyle.Render(cn.OptionAName)))
		sb.WriteString(fmt.Sprintf("  Branch B renamed to: %s\n", branchBStyle.Render(cn.OptionBName)))
	case "semantic":
		sb.WriteString("  Type: Semantic conflict\n")
		sb.WriteString(fmt.Sprintf("  Function: %s\n", cn.BaseName))
	default:
		sb.WriteString(fmt.Sprintf("  Type: %s\n", cn.ConflictType))
	}

	sb.WriteString("\n")
	sb.WriteString(conflictStyle.Render("  ─── Choose Resolution ───") + "\n")

	options := []struct {
		key   string
		label string
		style lipgloss.Style
	}{
		{"a", fmt.Sprintf("Keep branch A: %s", cn.OptionAName), branchAStyle},
		{"b", fmt.Sprintf("Keep branch B: %s", cn.OptionBName), branchBStyle},
	}
	if cn.BaseName != "" {
		options = append(options, struct {
			key   string
			label string
			style lipgloss.Style
		}{"o", fmt.Sprintf("Keep original: %s", cn.BaseName), originalStyle})
	}

	for i, opt := range options {
		cursor := "  "
		style := optionStyle
		if i == m.cursor {
			cursor = selectedStyle.Render(" ▸")
			style = selectedStyle
		}
		sb.WriteString(fmt.Sprintf("%s [%s] %s\n", cursor, opt.key, style.Render(opt.label)))
	}

	sb.WriteString("\n")
	sb.WriteString(hintStyle.Render("  ↑/k up · ↓/j down · enter/space select · a/b/o quick pick · q abort") + "\n")

	if len(m.resolutions) > 0 {
		sb.WriteString("\n")
		sb.WriteString(resolvedStyle.Render("  Previous resolutions:") + "\n")
		for _, r := range m.resolutions {
			sb.WriteString(fmt.Sprintf("    ✓ %s\n", resolutionString(r)))
		}
	}

	return sb.String()
}

func resolutionString(r ConflictResolution) string {
	switch r.Choice {
	case ChoiceA:
		return fmt.Sprintf("Conflict #%d: kept branch A (%s)", r.Index+1, r.CN.OptionAName)
	case ChoiceB:
		return fmt.Sprintf("Conflict #%d: kept branch B (%s)", r.Index+1, r.CN.OptionBName)
	case ChoiceO:
		return fmt.Sprintf("Conflict #%d: kept original (%s)", r.Index+1, r.CN.BaseName)
	default:
		return fmt.Sprintf("Conflict #%d: unresolved", r.Index+1)
	}
}

func ResolveConflictsTUI(conflictNodes []MergeConflictNode) []ConflictResolution {
	if len(conflictNodes) == 0 {
		return nil
	}

	p := tea.NewProgram(newConflictModel(conflictNodes), tea.WithAltScreen())
	m, err := p.Run()
	if err != nil {
		return defaultResolutions(conflictNodes)
	}

	if model, ok := m.(conflictModel); ok {
		if model.quitting || !model.allResolved {
			return defaultResolutions(conflictNodes)
		}
		return model.resolutions
	}

	return defaultResolutions(conflictNodes)
}

func defaultResolutions(conflictNodes []MergeConflictNode) []ConflictResolution {
	resolutions := make([]ConflictResolution, len(conflictNodes))
	for i, cn := range conflictNodes {
		resolutions[i] = ConflictResolution{
			Index:  i,
			Choice: ChoiceA,
			CN:     cn,
		}
	}
	return resolutions
}
