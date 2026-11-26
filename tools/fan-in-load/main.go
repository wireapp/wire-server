package main

import (
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"os/signal"
	"syscall"
)

func main() {
	ctx, cancel := signal.NotifyContext(context.Background(), os.Interrupt, syscall.SIGTERM)
	defer cancel()
	if err := run(ctx, os.Args[1:]); err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}

func run(ctx context.Context, args []string) error {
	if len(args) == 0 {
		return errors.New("usage: fan-in-load <setup|run|execute|clean|consume|produce|report> [flags]")
	}
	if args[0] == "run" {
		if len(args) != 2 {
			return errors.New("usage: fan-in-load run MANIFEST.json")
		}
		return runRole(ctx, args[1])
	}
	flags := flag.NewFlagSet(args[0], flag.ContinueOnError)
	var command func(context.Context) error
	switch args[0] {
	case "setup":
		command = setupCommand(flags)
	case "execute":
		command = executeCommand(flags)
	case "clean":
		command = func(context.Context) error { return cleanRun(os.Getenv("RUN_DIR")) }
	case "consume":
		command = consumeCommand(flags)
	case "produce":
		command = produceCommand(flags)
	case "report":
		command = reportCommand(flags)
	default:
		return fmt.Errorf("unknown command %q", args[0])
	}
	if err := flags.Parse(args[1:]); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return nil
		}
		return err
	}
	if flags.NArg() != 0 {
		return fmt.Errorf("unexpected argument %q", flags.Arg(0))
	}
	return command(ctx)
}

func readJSON(path string, value any) error {
	file, err := os.Open(path)
	if err != nil {
		return err
	}
	defer file.Close()
	decoder := json.NewDecoder(file)
	decoder.DisallowUnknownFields()
	if err := decoder.Decode(value); err != nil {
		return fmt.Errorf("%s: %w", path, err)
	}
	if err := decoder.Decode(new(any)); err != io.EOF {
		return fmt.Errorf("%s: expected one JSON value", path)
	}
	return nil
}

func newOutput(path string) (*os.File, error) {
	return os.OpenFile(path, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0600)
}
