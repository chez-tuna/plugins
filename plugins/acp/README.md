# acp

Runs coding agents that speak the Agent Client Protocol (ACP), such as Claude Code through its adapter `claude-agent-acp`, and turns what they say into Tuna records: each session's conversation, the permissions the agent asks for, its modes, configuration options, commands, plan, usage, the last turn's stop and its login. One program runs per agent, and every session of that agent goes over it.
