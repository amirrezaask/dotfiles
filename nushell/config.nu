# Nushell config mirroring fish/config.fish. Each concern lives in modules/;
# `sync` links that folder next to every config.nu link so these resolve.

$env.config.show_banner = false

source modules/prompt.nu
source modules/title.nu
source modules/completion.nu
source modules/history.nu
source modules/keys.nu
source modules/git.nu
source modules/aliases.nu
source modules/ai.nu
