package cliext

import (
	"bufio"
	"fmt"
	"io"
	"net/http"
	"os"
	"path/filepath"
	"runtime"
	"strings"

	"github.com/hasura/graphql-engine/cli/v2"
	"github.com/hasura/graphql-engine/cli/v2/internal/errors"
)

func getCliExtFileContent(ec *cli.ExecutionContext) ([]byte, error) {
	var op errors.Op = "cliext.getCliExtFileContent"

	cliExtBinName := "cli-ext"
	if runtime.GOOS == "windows" {
		cliExtBinName = "cli-ext.exe"
	}

	cliExtFileContent, err := cliExtFS.ReadFile(
		filepath.ToSlash(filepath.Join("static-bin", runtime.GOOS, runtime.GOARCH, cliExtBinName)),
	)
	if err == nil {
		ec.Logger.Debug("cli-ext: setting up using cli-ext embedded in cli binary")

		return cliExtFileContent, nil
	}

	cliExtVersion := "v2.4.0-beta.3"

	ec.Logger.Warn("Unable to find an embedded cli-ext. So trying to fetch it from CDN")
	ec.Logger.Warn("Tip: --cli-ext-path can be used for setting up cli-ext from local file system")

	CDNpath := fmt.Sprintf(
		"https://graphql-engine-cdn.hasura.io/cli-ext/releases/versioned/%s/cli-ext-%s-%s",
		cliExtVersion,
		runtime.GOOS,
		runtime.GOARCH,
	)

	resp, err := http.Get(CDNpath)
	if err != nil {
		return nil, errors.E(op, err)
	}
	defer resp.Body.Close()

	if resp.StatusCode != http.StatusOK {
		return nil, errors.E(
			op,
			fmt.Errorf(
				"error downloading cli-ext from CDN %s with status code: %d",
				CDNpath,
				resp.StatusCode,
			),
		)
	}

	b, err := io.ReadAll(bufio.NewReader(resp.Body))
	if err != nil {
		return b, errors.E(op, err)
	}

	return b, nil
}

// Setup sets up cli-ext binary for using it in various cli commands.
func Setup(ec *cli.ExecutionContext) error {
	var op errors.Op = "cliext.Setup"

	if ec.CliExtSourceBinPath != "" {
		// Run the given binary where it is instead of a copy of it, so it
		// starts the same way it does when run by hand.
		ec.Logger.Debug("cli-ext: setting up using --cli-ext-path binary")

		binPath, err := filepath.Abs(ec.CliExtSourceBinPath)
		if err != nil {
			return errors.E(op, fmt.Errorf("error resolving --cli-ext-path: %w", err))
		}

		info, err := os.Stat(binPath)
		if err != nil {
			return errors.E(op, fmt.Errorf("--cli-ext-path %s: %w", binPath, err))
		}

		if info.IsDir() {
			return errors.E(
				op,
				fmt.Errorf("--cli-ext-path %s is a directory, not the cli-ext binary", binPath),
			)
		}
		// The binary is no longer copied to a cli-ext(.exe) file with 0755
		// permissions, so it has to be runnable as given.
		if runtime.GOOS == "windows" {
			if !strings.EqualFold(filepath.Ext(binPath), ".exe") {
				return errors.E(
					op,
					fmt.Errorf("--cli-ext-path %s must point to an .exe file", binPath),
				)
			}
		} else if info.Mode()&0o111 == 0 {
			return errors.E(
				op,
				fmt.Errorf("--cli-ext-path %s is not executable (try chmod +x)", binPath),
			)
		}

		ec.CliExtDestinationDir = ""
		ec.CliExtDestinationBinPath = binPath

		return nil
	}

	parentDirPath := filepath.Join(ec.GlobalConfigDir, "cli-ext", ec.Version.GetCLIVersion())

	err := os.MkdirAll(parentDirPath, 0o755)
	if err != nil {
		return errors.E(
			op,
			fmt.Errorf("error creating base directory while setting up cli-ext: %w", err),
		)
	}

	cliExtDirPath, err := os.MkdirTemp(parentDirPath, "cli-ext-*")
	if err != nil {
		return errors.E(
			op,
			fmt.Errorf("error creating directory while setting up cli-ext: %w", err),
		)
	}

	ec.CliExtDestinationDir = cliExtDirPath

	cliExtBinName := "cli-ext"
	if runtime.GOOS == "windows" {
		cliExtBinName = "cli-ext.exe"
	}

	cliExtBinPath := filepath.Join(cliExtDirPath, cliExtBinName)

	cliExtFileContent, err := getCliExtFileContent(ec)
	if err != nil {
		return errors.E(op, fmt.Errorf("error reading cli-ext binary: %w", err))
	}

	err = os.WriteFile(cliExtBinPath, cliExtFileContent, 0o755)
	if err != nil {
		return errors.E(op, fmt.Errorf("error unpacking binary while setting up cli-ext: %w", err))
	}

	ec.CliExtDestinationBinPath = cliExtBinPath

	return nil
}

// Cleanup removes the directory Setup unpacked cli-ext into. A binary given
// with --cli-ext-path is never removed.
func Cleanup(ec *cli.ExecutionContext) {
	if ec.CliExtDestinationDir == "" {
		return
	}

	_ = os.RemoveAll(ec.CliExtDestinationDir)
}
