import Lake

open System Lake DSL

package leanllm where
  version := v!"0.3.0"

require leanhttp from git "https://github.com/theoriclabs/leanhttp" @ "v0.8.0"

target leanllm_flock.o pkg : FilePath := do
  let oFile := pkg.buildDir / "leanllm_flock.o"
  let srcJob ← inputTextFile <| pkg.dir / "bindings" / "leanllm_flock.c"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile srcJob weakArgs (traceArgs := #["-fPIC", "-std=c11", "-O2"]) (extraDepTrace := getLeanTrace)

extern_lib leanllm_flock pkg := do
  let obj ← leanllm_flock.o.fetch
  buildStaticLib (pkg.staticLibDir / nameToStaticLib "leanllm_flock") #[obj]

@[default_target]
lean_lib Leanllm where
  needs := #[leanllm_flock]

@[default_target]
lean_exe leanllm where
  root := `Main

lean_lib LeanllmTests where
  roots := #[`LeanllmTests.Baseline, `LeanllmTests.Golden, `LeanllmTests.Structured, `LeanllmTests.Replay, `LeanllmTests.OAuth]

@[test_driver]
lean_exe «leanllm-tests» where
  root := `LeanllmTests
