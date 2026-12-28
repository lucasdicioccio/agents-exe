# Migration Guide

History: the move from one Runtime per agent to the OS model
(`System.Agents.OS.*`) is finished.

The old Runtime, the compatibility layer between the two
(`System.Agents.OS.Compat`) and the migration phases are no longer in the
code, so there is nothing to migrate and no phase to choose. What is left of
`System.Agents.Runtime` is a placeholder that says it is deprecated.

- [Architecture](architecture.md): how the parts fit together now.
- [OS API reference](OS-API.md): the `System.Agents.OS.*` modules.
- [Embedding the runner](agents-server.md#embedding-the-runner-in-your-own-program):
  running agents from a Haskell program.
