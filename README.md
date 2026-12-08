# Turing Machines to Dynamical Systems

A small Haskell library and viewer showing how Turing machines are encoded in
dynamical systems.

## History

In 1990–91, Cristopher Moore introduced *generalized shifts* (here called
*shift computers*). They are dynamical systems on bi-infinite sequences that
can simulate any Turing machine. Moore also showed that a shift computer is
conjugate to a piecewise affine, area-preserving map defined on a Cantor set
in the unit square.

Cardona, Miranda, Peralta-Salas and Presas used exactly this construction in
2021. They extended the map to an area-preserving diffeomorphism of a disk,
realised it as the Poincaré map of a Reeb/Beltrami field, and concluded that
the incompressible Euler equations on a 3-manifold (with a suitable metric)
are Turing complete.

- C. Moore, *Unpredictability and undecidability in dynamical systems*, PRL 64 (1990) 2354.
- C. Moore, *Generalized shifts: unpredictability and undecidability in dynamical systems*, Nonlinearity 4 (1991) 199.
- R. Cardona, E. Miranda, D. Peralta-Salas, F. Presas, *Constructing Turing complete Euler flows in dimension 3*, PNAS 118 (2021), arXiv:2012.12828.

## The project

All modules are in `src/`:

| Module           | Contents |
|------------------|----------|
| `Tape`           | bi-infinite sequences with finite support (a zipper around position 0) |
| `TuringMachines` | Turing machines `TM q a` with transition function `δ : Q × Σ → Maybe (Q × Σ × Move)` |
| `ShiftDynamics`  | shift computers `SC a`: a window `lo..hi`, a shift `F` and a rewrite `G`; one step is `s ↦ σ^F(s ⊕ G)` |
| `Conversion`     | `tmToSC` (Moore's construction, alphabet `Q ∪ Σ`, window `-1..1`) and `scToTM` (a TM simulating an SC) |
| `VisDynamics`    | the Cantor-square encoding and the piecewise affine map, block by block, plus JSON export |
| `Json`           | a minimal JSON writer |
| `Examples`       | flipper, binary incrementer, 3-state busy beaver, a reversible 2-state TM (zigzag), Minsky's universal (7,4) TM, Moore's example 1, logic gate SCs, the universal SC |

Two more pieces sit on top of the library:

- `app/Main.hs`: a command line tool that runs the examples and exports them.
- `viewer/index.html`: a static page that animates an exported file. Four
  panels show the same step:
  - **(a) Turing machine:** the tape with the moving head and the transition
    table. For an example given as a shift computer, this is the machine
    `scToTM` builds; its steps between two shift-computer steps are played
    in between.
  - **(b) Shift computer:** the sequence with its window, the rule applied in
    this step, all rules and the space-time diagram.
  - **(c) Orbit:** the invariant Cantor set (grey, up to some depth), its
    halting configurations (white: the blocks on which f is the identity) and
    the current point (red) with a fading trail of the last steps.
  - **(d) The map f, iterated:** the blocks of f, coloured by the rule they
    follow (halting blocks white), after as many applications of f as the
    current step. In one step every piece moves to its image. On the way its
    width is scaled by `b^(-F t)` and its height by `b^(F t)`, so the area
    stays constant. Playing the orbit iterates f, so the colours are cut up
    and mixed more and more. Pieces smaller than a pixel are merged and their
    colours blended; a piece fades where f^k covers only part of it. If the
    images of two blocks overlap, f is not injective, and a warning below the
    panel says so.

  Panels (c) and (d) zoom to the smallest square around the invariant set.

### Cantor-square encoding

For an alphabet with `n` letters, a sequence `s` is sent to

    x = Σ_{i≥1} d(s₋ᵢ) b^(-i),    y = Σ_{i≥0} d(sᵢ) b^(-i-1),    b = 2n-1,  d(kth letter) = 2k.

For a binary alphabet this is the square ternary Cantor set used by Cardona et
al. On each block (fixed cells in the window) the shift computer is a
translation followed by `(x, y) ↦ (b^-F x, b^F y)`, so it preserves area.

**Invariant set.** The map f is only drawn on an invariant subset: for a plain
shift computer, all sequences; for the shift computer of a Turing machine, the
valid configurations only (a state at position 0, tape symbols elsewhere).
Moore's construction fixes every window that is not `t₋₁ q t₀`. On all of
`(Q ∪ Σ)^ℤ` the map is therefore never injective: `l . q t₀ p`, with a
second state `p`, steps to the fixed point `t₀' . q' p`. (Cardona et al.,
Lemma 5.5, overlook this.) On the valid configurations, f is a bijection exactly
when the Turing machine is reversible and never halts. Only then is it an
area-preserving homeomorphism of the Cantor set, with pairwise disjoint images.
`VisDynamics.overlaps` checks this.

- `zigzag` is reversible: no overlaps.
- The flipper, incrementer and busy beaver halt and merge configurations, and
  Moore's example 1 is not injective either. For all of these, some images
  overlap or land on fixed (halting) blocks.

## Usage

### Build and test

Requires GHC and cabal (on NixOS: `nix-shell -p ghc cabal-install`).

```
cabal build
cabal test        # checks the examples and both conversions
cabal repl        # explore the library in GHCi
```

### Command line

```
cabal run turing2ds -- list                          # list the examples
cabal run turing2ds -- tm NAME INPUT [STEPS]         # run a Turing machine
cabal run turing2ds -- sc NAME INPUT [STEPS]         # run a shift computer (TMs via Moore's construction)
cabal run turing2ds -- export NAME INPUT STEPS FILE  # write JSON for the viewer
```

For example:

```
cabal run turing2ds -- tm increment 1011
cabal run turing2ds -- sc and 1011,1101 10
cabal run turing2ds -- export busybeaver "" 16 bb.json
```

### Viewer

Open `viewer/index.html` in a browser and load an exported JSON file (file
button or drag and drop). To use the example menu, serve the folder over HTTP:

```
python3 -m http.server -d viewer      # then open localhost:8000
```

`localhost:8000/?file=examples/minsky.json&step=30` opens a file at a given
step. Controls:

- `◀`/`▶` or the arrow keys step, *play* or space runs the orbit, and you can
  click a row of the space-time diagram to jump to that step. *speed* sets
  the time per step; all four panels move within it.
- In (c), *Cantor depth* sets how many levels of the Cantor set are drawn and
  *trail* sets how many past steps are shown. Click on the Cantor set to
  start a new run there: the cells fixed by the square under the mouse (as
  deep as drawn) are the input, all other cells are blank. The viewer runs
  the shift computer from its rules and the Turing machine from its table
  (for at least 40 steps, or until it halts). *back to the file's input*
  restores the loaded run.
- In (d), drag *t* to scrub between f^(k-1) (t = 0) and f^k (t = 1). Hover
  over a block to see its cells and its shift.

## Open points

- The input encoding (how a tag system is written on the tape) and the start
  state of Minsky's UTM are still missing; see Minsky, *Computation*, §14.8.
- A reversible universal TM (e.g. Morita–Yamaguchi, 17 states, 5 symbols) still
  has to be added. Its shift computer is a bijection, as in Cardona et al.
- The viewer moves each block on a straight line from its domain to its image.
  This keeps areas but is not the area-preserving isotopy of the whole disk
  from Cardona et al. (Prop. 6.1): blocks may overlap on the way.

## Collaborators

The project was started by [Milan Zerbin](https://milan.zerb.in), [Søren Dyhr](https://sites.google.com/upc.edu/complexfluids/who-are-we/s%C3%B8ren-istv%C3%A1n-adorj%C3%A1n-dyhr) and Jessica Ploner at this [wonderful conference](link) in Barcelona in 2022. The architectural choices for the code are by Milan, as are the modules TuringMachines, ShiftComputers, and Conversion. 
The project was advanced by heavy use of Claude Opus 5.5, and the entire implementation of the visualization is more or less autogenerated. 

## License

This project is licensed under the [GNU GPL v3.0](https://www.gnu.org/licenses/gpl-3.0.en.html).
