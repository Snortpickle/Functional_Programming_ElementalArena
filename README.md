# Elemental Arena

A turn-based Haskell game for the Functional Programming final project.
Jevgenijs Pitkevičs

## Start in VS Code

Open the ElementalArena folder and choose Terminal > New Terminal.
Tested with GHC 9.10.3. Only the base package is needed.

    runghc Main.hs
    runghc Main.hs rules
    runghc Tests.hs

For larger simulations compile once in PowerShell.

    ghc -O2 Main.hs -o arena
    .\arena.exe simulate 1000

Alternatively use runghc Main.hs simulate 1000. Interpreted simulations are slower.
Set NO_COLOR to disable ANSI colours.

## Playing

Choose 1 to play against the computer, 2 to share the keyboard or 3 to
watch two bots. Select both elements. A acts first. Use 1 Strike, 2 Skill, 3 Mend or 4 Guard.
Dimmed actions are unavailable. Use ? for the guide, h for history or q to leave. In spectator mode,
press Enter to advance one turn or a to finish. History lasts until you
return to the menu. Option 4 runs simulations, 5 shows rules and 6 exits.

Each fighter starts with 100 HP, 40 MP and two heals. The mana cap is 60.
Fire beats Earth, Earth beats Lightning, Lightning beats Water and Water
beats Fire. Advantage adds 4 damage. Base damage is attack minus defence.

| Element | ATK | DEF | Skill | MP | Extra damage and effect |
| --- | ---: | ---: | --- | ---: | --- |
| Fire | 19 | 3 | Ember | 25 | +5 and 4 burn damage for two turns |
| Water | 17 | 5 | Tide | 25 | +6 and restore up to 7 HP from damage dealt |
| Earth | 16 | 6 | Thorns | 25 | +6 and 3 poison damage for three turns |
| Lightning | 18 | 4 | Bolt | 40 | Opponent misses one turn |

Strike restores 10 MP. Guard restores 15 MP and absorbs up to 18 damage
until the next action. A fully blocked skill cannot inflict a new effect.
Mend costs 20 MP, clears burn and poison and heals up to 23 HP.
Damage over time applies after the affected fighter acts, even during
stun recovery. Reapplying an effect resets its duration. A simultaneous
knockout or reaching 60 turns without a knockout gives a draw.

## Design and verification

Battle.hs models immutable states and validates each transition with
Either. AI.hs searches three individual turns, including the candidate
move, with alpha-beta pruning. Terminal scores reward quick victories.
The heuristic weighs HP, mana, shields, remaining heals and status effects.
The strategy is deterministic and can miss threats beyond its horizon.

Simulation.hs accepts a strategy as a function. Interface.hs renders compact screens. Main.hs handles terminal
I/O. Tests.hs checks 17 rules, compares 84 search scores against unpruned
Minimax and checks state bounds and termination in 24 complete battles.

## Reading the simulation

The file sample-results.txt records a 1,000-battle run. Win percentage means wins
divided by appearances, including draws. A turn is one action or recovery.
Each pair of games swaps the starting side. Use even counts for paired
initiative. The first 12 games cover the six distinct matchups at 40 MP.
The full 2,028 games cover all 13 x 13 starting mana pairs from 0 to 60
in steps of five, six matchups and two starting sides. Equal mana pairs
come first, followed by mirrored unequal pairs. Smaller runs use a prefix.
These are reproducible scenarios, not independent random trials. Results
describe the specified bot and starting conditions, not human win rates.

## License

Copyright (C) 2026 Jevgenijs Pitkevičs

Elemental Arena is free software. You can redistribute it and/or modify
it under the terms of version 3 of the GNU General Public License as
published by the Free Software Foundation.

Elemental Arena is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY, without even the implied warranty of MERCHANTABILITY
or FITNESS FOR A PARTICULAR PURPOSE. See the [GNU General Public License](LICENSE)
for more details.

SPDX-License-Identifier: GPL-3.0-only
