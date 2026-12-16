# Failure patterns from previous reviews

Use the relevant cases to test a hypothesis. Confirm the behavior in this project
before reporting a finding.

## Web delivery

- **Offline launch.** A precached URL redirects and the cached response fails
  on navigation. Check the final response and reopen the installed app offline.
- **Lost edits.** A stale chunk triggers an automatic reload during an active
  session. Check whether unsaved work survives a deployment and recovery.
- **Search visibility.** Links shown only to crawlers can amount to cloaking.
  Compare accessible navigation with the content supplied to crawlers.
- **Missing previews.** Some messaging clients omit WebP Open Graph images.
  Check the target client and its supported fallback formats.

## Payments and authentication

- **Duplicate charges.** A client timeout can occur after the server commits
  a payment. In a sandbox, verify that retrying reconciles the original operation
  or reuses its idempotency key.
- **Weak password hashing.** A broad environment check can select test costs
  outside tests. Verify the default and ensure that only tests opt into low costs.

## Content handling

- **Corrupted text.** JavaScript string replacements interpret tokens such as
  `$&` in user or catalog data. Test literal round trips and use a replacement
  callback when the inserted text must remain unchanged.
