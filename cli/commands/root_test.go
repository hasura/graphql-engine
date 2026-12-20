package commands

import (
	"testing"

	"github.com/stretchr/testify/assert"
)

func TestLogLevelFromArgs(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{"no flag keeps fallback", []string{"migrate", "apply"}, "debug"},
		{"separate value", []string{"migrate", "apply", "--log-level", "INFO"}, "INFO"},
		{"equals value", []string{"--log-level=WARN", "version"}, "WARN"},
		{
			"other flags with values are ignored",
			[]string{"metadata", "apply", "--endpoint", "http://localhost:8080", "-H", "X-A: b", "--log-level", "ERROR"},
			"ERROR",
		},
		{"after help flag", []string{"version", "-h", "--log-level", "INFO"}, "INFO"},
		{"after terminator is ignored", []string{"plugin", "--", "--log-level", "INFO"}, "debug"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			assert.Equal(t, tt.want, logLevelFromArgs(tt.args, "debug"))
		})
	}
}
