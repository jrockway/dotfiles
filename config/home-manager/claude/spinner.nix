# Spinner customization, merged into ~/.claude/settings.json alongside
# permissions.nix and auto-mode.nix (see home.activation.claudeMergeSettings in
# home.nix).
#
# Both keys are objects, not bare arrays. A bare array here makes Claude Code
# reject ~/.claude/settings.json wholesale at startup ("spinnerVerbs: Expected
# object") — permissions, hooks and all.
#
# Winter 2026 outfit, chosen by the dog. The dog is a husky this season.
{
  # What the spinner says while Claude works. "replace" drops the stock verbs
  # entirely; "append" would keep them in the rotation alongside these.
  spinnerVerbs = {
    mode = "replace";
    verbs = [
      # Any dog, any season.
      "Fetching"
      "Sniffing"
      "Digging"
      "Barking"
      "Wagging"
      # In harness. Gee and haw are the musher's right and left, the gangline
      # is the line the whole team pulls on, and the serum went to Nome by dog
      # sled in 1925.
      "Awooing"
      "Mushing"
      "Breaking trail"
      "Pulling the sled"
      "Geeing and hawing"
      "Untangling the gangline"
      "Testing the ice"
      "Tracking pawprints"
      "Running serum to Nome"
      "Hauling it home"
      # Off the clock.
      "Zooming through snowdrifts"
      "Snoot-plowing powder"
      "Catching snowflakes"
      "Rolling in fresh snow"
      "Chasing snowshoe hares"
      "Burying bones in a snowbank"
      # Zsh was shed in the fall; bash is what grew in underneath (env.SHELL in
      # home.nix).
      "Growing a bash undercoat"
      "Tucking nose under tail"
      "Howling at the aurora"
    ];
  };

  # A few tips appended to the stock rotation. excludeDefault = true would
  # replace the built-in tips instead of adding to them. The label replaces the
  # "Tip" prefix on these only, so the dog's tips are told apart from the stock
  # ones.
  spinnerTipsOverride = {
    label = "Awoo";
    tips = [
      "Bark! means the smoking gun. Bark! Bark! means it's confirmed."
      "jj st before jj new: @ is often already on the target commit."
      "Honeycomb result JSON links are curl-able for ~15 minutes: exact data for charts."
      "exec bash leaves $SHELL pointing at the old shell; whatever reads $SHELL still launches it."
    ];
  };
}
