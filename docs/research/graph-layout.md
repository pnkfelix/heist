# Graph layout: a survey of algorithm families and optimisation criteria (2D and 3D)

Research for blueprint's graphs (`docs/blueprint.md`), 2026-11-27, at the
user's request: a broad view of layout algorithms and of the criteria one
might optimise. Made by a research agent (Claude Opus) that read sources
on the web; nothing here was decided, and nothing in blueprint was
changed for it. Where it speaks of "your library", it means blueprint's
graph layout as it was that day: DFS back edges, longest-path layering,
dummy nodes for long edges, one downward barycenter pass, each row
centred, straight polyline edges, cycle-closing edges down the right.

**How each claim is marked**
- **[H-n]**: checked in chapter n of the *Handbook of Graph Drawing and Visualization* (Tamassia, ed.). The text of chapters 2, 5, 7, 9, 12, 13, 14 and 15 was extracted and the relevant passages read.
- **[S]**: checked against an abstract, a publisher record, project documentation, or a secondary paper that quotes the primary one.
- **[I]**: the agent's own inference or general knowledge, not checked against a source.

## 1. Taxonomy of layout families

### 1.1 Layered (hierarchical), the Sugiyama framework

**Core idea.** Make the graph acyclic, assign each node to a layer, insert dummy nodes on edges that span several layers, order the nodes within each layer to reduce crossings, assign x coordinates, then route the edges. Sugiyama, Tagawa and Toda introduced it in 1981 [H-13].

**What it optimises.** Edges point in a consistent direction ("flow"), crossings are few, long edges are straight, and the drawing is compact.

**Suits and fails.** It suits DAGs and graphs that are nearly DAGs: dependencies, call graphs, control-flow graphs, state machines. It does poorly on dense graphs, undirected graphs, and graphs with many cycles, where the reversed edges become arbitrary.

**Implementations.** Graphviz `dot`, ELK Layered, dagre, OGDF's SugiyamaLayout, yFiles.

| Phase | Options (with cost) | Notes |
|---|---|---|
| Cycle removal (minimum feedback arc set, which is NP-hard [H-13]) | DFS back edges, O(V+E). Eades–Lin–Smyth greedy, linear time. Berger–Shor, O(V+E), the first algorithm with approximation ratio below 2 in the worst case. | The Handbook says DFS can reverse up to \|E\|−\|V\|−1 edges on dense digraphs. The greedy ordering "reportedly gives smaller FSs than … depth-first search" [H-13]. ELK's default is `GREEDY` [S]. |
| Layering | Longest path: linear and simple, but wide. Coffman–Graham: O(V²), bounds the width W, needs the transitive reduction first. Network simplex (Gansner et al. 1993): minimises total edge span, which is the integer program Σ w(e)·(rank(v)−rank(u)) subject to span ≥ minlen. MinWidth heuristic and vertex promotion. Exact ILP / branch-and-cut. | Minimum width with dummy nodes counted is NP-hard. Bounding both width and height is NP-hard. Coffman–Graham layerings have many dummy nodes [H-13]. ELK and dagre both default to network simplex [S]. |
| Crossing reduction (NP-hard even for two layers with one side fixed, Eades & Wormald 1994 [H-13]) | Layer-by-layer sweeps (down, then up, repeated) using barycenter, median, greedy switch, or sifting. Bilayer crossings can be counted in O(E log V) (Barth et al.). | The median heuristic guarantees at most 3× the optimal crossings, and both median and barycenter find a crossing-free order if one exists. In the experiments the Handbook reports, iterated barycenter was "the clear champion": within 3% of optimal on sparse graphs and easier to implement. Global sifting is claimed about 20% better than barycenter but is slow [H-13]. |
| x-coordinate assignment | Sugiyama's quadratic program. Gansner's LP / network simplex on an auxiliary graph, minimising Σ\|x(u)−x(v)\|. Sander's pendulum method. Brandes–Köpf. | Brandes–Köpf is "considered to be the algorithm of choice", runs in linear time, and gives each long edge at most two bends. It computes 4 alignments (upper or lower medians × left or right), compacts the blocks, and takes the average median of the 4 results [H-13]. A 2020 erratum fixes two flaws in one subroutine without changing the running time [S]. ELK's alternatives are `BRANDES_KOEPF`, `networkSimplex` and `linearSegments` [S]. |
| Edge routing | Polyline, orthogonal, or spline. | `dot` draws splines through the space left between nodes [S, Gansner 1993 abstract]. ELK defaults to orthogonal routing with ports [S]. |
| Edge labels | `dot` gives each label its own virtual node by doubling every edge's minimum length (`minlen`) and halving `ranksep` [S, Graphviz `rank.c`, 2017 snapshot]. | ELK places labels with `MEDIAN_LAYER`, `SMART_DOWN` and similar options [S]. |

Your library has two of the known weaknesses, and each maps to one phase:
- **Rows centred independently.** The literature's answer is a coordinate-assignment step such as Brandes–Köpf or network simplex on x, rather than centring each row.
- **Only one barycenter pass.** The usual practice is several down and up sweeps that keep the best ordering found.

### 1.2 Force-directed and energy-based

| Method | Core idea and cost | Notes |
|---|---|---|
| Tutte (1963) barycentric | Fix the outer face, put every other vertex at the mean of its neighbours. A linear system. | Guarantees a planar drawing of a 3-connected planar graph, unlike almost all other force methods. Vertices often bunch together [H-12; the bunching is I]. |
| Eades (1984) spring embedder | Logarithmic springs plus repulsion. Aimed at about 30 vertices. | [H-12] |
| Fruchterman–Reingold (1991) | Attraction along edges, repulsion between all pairs, and a cooling "temperature". Each iteration costs O(E + V²); a grid reduces repulsion to about O(V) for evenly spread sparse graphs. | Adds even vertex distribution as a goal. Works in 2D or 3D [H-12]. |
| Kamada–Kawai (1989) | Springs whose rest length is the graph-theoretic distance. Needs all-pairs shortest paths, O(V³) or O(V² log V + VE), and O(V²) memory. Moves one vertex at a time. | [H-12] |
| Stress majorization (Gansner, Koren, North 2004) | Minimise Σ w_ij(‖X_i−X_j‖−d_ij)² with w_ij = d_ij⁻². Majorization is guaranteed to converge. | The objective is the MDS stress, used for graphs as early as 1980 [H-12, S]. Brandes & Pich recommend combining two simple MDS-style algorithms; read as classical scaling followed by majorization, but not confirmed. Later work found stochastic gradient descent no better than majorization [S]. |
| Multilevel | GRIP; Walshaw 2003; Quigley–Eades with Barnes–Hut, O(V log V) for repulsion; Hu 2005 = Graphviz `sfdp`; FM³ (Hachul & Jünger 2004), O(V log V + E) worst case. | [H-12; the FM³ bound comes from the secondary TopoLayout paper, S] |

- **What these optimise.** Uniform edge length, even distribution, symmetry. Stress methods also make distances in the drawing track graph distances.
- **Where they fail.** Many local minima [H-12]. No sense of direction. Results vary from run to run unless seeded. Large hub nodes cause clutter.
- **Implementations.** Graphviz `neato` / `fdp` / `sfdp`, d3-force, OGDF, Gephi.

### 1.3 Spectral

- **Idea.** Use eigenvectors of the Laplacian (Hall 1970; Koren 2003/2005) as coordinates. This minimises the Hall energy xᵀLx under orthogonality constraints [S].
- **Strengths.** A global optimum and fast (a few eigenvectors).
- **Weaknesses [I].** Sparse graphs with tree-like parts collapse, and nodes overlap. It needs floating-point eigensolvers. It is mainly used to initialise force methods or for large meshes.

### 1.4 Trees

- **Reingold–Tilford (1981).** Binary trees. Lays out subtrees, then pushes them together along their contours; linear time.
- **Walker (1990).** Extends this to ordered general trees but is quadratic in the worst case. Buchheim, Jünger and Leipert (2002) made it linear.
- **Other approaches.** HV drawings, radial or balloon layouts, and area-optimal layouts such as O(n) area for binary trees [H-5].
- **Evidence.** In one experimental study, Reingold–Tilford scored worse on almost all ten measures and gave much worse aspect ratios [H-5]. It is still the standard "tidy" look.

### 1.5 Radial and circular

- **Radial.** A polar transform of a level drawing [H-5]. Bachmaier adapted the Sugiyama framework to radial drawings.
- **Circular.** Nodes on one or more circles. The work is minimising crossings by ordering nodes on the circle, which is NP-hard [H-9 covers this; the hardness line was not quoted].
- **Suits.** Small cyclic structures and showing clusters. It tells you little about direction.

### 1.6 Orthogonal and planarization-based: topology–shape–metrics (TSM)

Three steps:
1. **Planarize.** Find a planar subgraph, re-insert the remaining edges, and turn each crossing into a dummy vertex [H-2].
2. **Orthogonalise.** Bend minimisation for a *fixed* embedding is a min-cost flow (Tamassia 1987): angles are the commodities flowing between vertices and faces [H-7, S]. Over all embeddings it is NP-hard (Garg & Tamassia) [S, H-7]. For maximum degree 3 it is polynomial [H-7].
3. **Compact.** Turn the shape into coordinates.

- **Degree.** Vertices of degree above 4 need box or "Kandinsky"-style vertices [H-7].
- **Strengths.** Excellent angular resolution, few crossings. Suits schematics, UML and data-flow diagrams.
- **Weaknesses.** Complex to implement: planarity testing and embedding, flow, compaction. There is no inherent flow direction.
- **Implementations.** OGDF, GDToolkit, yFiles.
- **HOLA** (Kieffer, Dwyer, Marriott, Wybrow, about 2016) designed orthogonal layout from user studies. Users liked compactness, "gridiness" and symmetry, and disliked crossings [S, secondary summary].

### 1.7 Constraint-based

- **Idea.** Stress majorization plus separation constraints x_v − x_u ≥ g, solved as a quadratic program by gradient projection (IPSep-CoLa, Dwyer, Koren, Marriott 2006) [S].
- **Constraints supported** (Graphviz's implementation): directed edges point down, node non-overlap, cluster containment, cluster/node non-overlap [S].
- **Speed.** Reported to be close to unconstrained stress [S].
- **Implementations.** WebCola in JavaScript (groups, alignment constraints [S]) and libcola / libavoid in the Adaptagrams C++ library [I].
- **Suits.** "Mostly downward but force-like" layouts, user-pinned alignments, and groups.

### 1.8 Dimensionality reduction

- **tsNET** (Kruiger et al. 2017) runs t-SNE on shortest-path distances. It scored best on neighbourhood preservation against seven other methods. It is slow on large graphs [S].
- **UMAP-style layouts** are similar [I].
- **Optimises.** Local neighbourhoods and cluster structure, not edge readability.
- **Fit for blueprint.** Overkill below 100 nodes [I].

### 1.9 Non-node-link representations

- **Adjacency matrices.** Ghoniem, Fekete & Castagliola (2004) found matrices beat node-link diagrams on most tasks above about 20 vertices, except path finding. A later, larger online replication found node-link more accurate and faster at 20 and 50 nodes [S]. The evidence is contested and depends on the task.
- **Other forms [I].** Arc diagrams, Dependency Structure Matrices for software modules, and small multiples (one panel per relation).

### 1.10 Compound and clustered graphs

- Nested boxes: ELK hierarchical layout, `dot` clusters, Sander's compound layered layout, Forster's crossing reduction for compound graphs (cited by dagre) [S].
- **Hierarchical edge bundling** (Holten 2006). Keep a tree layout and draw each extra adjacency edge as a B-spline bent toward the tree path between its endpoints [S].

### 1.11 Dynamic and incremental layout

- **Mental map** (Misue, Eades, Lai, Sugiyama 1995). Adjust a layout rather than recreate it, so the user's picture of it survives [S].
- **The conflict** between readability of each layout and stability across layouts is stated explicitly in [H-12].
- **Mechanisms.** Pin existing nodes, add a penalty for moving them, or use "semi-interactive" crossing minimisation that keeps the previous order (ELK) [S].

### 1.12 Edge routing and labelling as separate stages

- **Routing [I].** Can run after any placement. Options:
  - Orthogonal routing on a grid or visibility graph, with A* and a penalty per bend.
  - Spline routing through free space, as `dot` does.
  - Separating parallel edges by offsetting them ("nudging").
- **Label placement.** Node-label and edge-label placement are both NP-hard. Heuristics include simulated annealing, which "outperforms … local and exhaustive search" for node labels, and a matching-based method for edge labels [H-15].

## 2. Catalogue of criteria

| Criterion | Precise statement | Hardness / conflicts | Evidence |
|---|---|---|---|
| Crossings | Number of pairs of edges that intersect away from a shared endpoint | Crossing number is NP-complete (Garey & Johnson 1983). Two-layer crossing minimisation is NP-hard [H-13, S]. Conflicts with area, symmetry and uniform length. | The strongest evidence of all: Purchase 1997 found crossings by far the most important [S]. Ware et al. 2002: crossings *on the path being traced* matter, more than the total [S]. |
| Crossing angle | Minimum (or mean) angle at the crossings | Conflicts with compactness | Huang, Eades, Hong: larger angles are easier to read, and near 90° a crossing costs little [S] |
| Bends | Total bends, maximum per edge | Polynomial for orthogonal drawings with a fixed embedding, NP-hard otherwise [H-7] | Moderate effect (Purchase) [S] |
| Path continuity | How straight a multi-edge path is | Not usually optimised directly [I] | Second only to path length for path tracing (Ware et al. 2002) [S] |
| Edge length | Total, maximum, and variance (uniformity) | Most are NP-hard on a grid [I]. In 3D orthogonal drawings, minimising total length is NP-hard [H-14]. Conflicts with flow. | Weak or mixed |
| Area / aspect ratio | Bounding-box area at a minimum resolution; width : height | Minimum-width layering is NP-hard [H-13]. Conflicts with symmetry and angular resolution. | Matters practically (pages, screens); weak human evidence |
| Angular resolution | Smallest angle between edges at a vertex | Conflicts with area | Some; Lombardi drawings maximise it, and evidence that they help is mixed [H-12] |
| Symmetry | Displayed automorphisms | Finding a maximal symmetric drawing is generally NP-hard [I; H-3 not read] | Weak: Purchase's preliminary study was inconclusive, the 1997 study found a lesser effect [S] |
| Node distribution / overlap | Minimum node separation; no overlapping boxes | Removing overlaps while preserving order is itself an optimisation problem [S, Misue 1995] | Overlap is a hard requirement, not just a preference [I] |
| Edge–node overlap | An edge passes through a node it is not incident to | Routing problem | Strongly disliked [I]; a predictor of preferred 3D viewpoints [S] |
| Flow / direction consistency | Fraction of edges pointing the chosen way | Fewest reversed edges = feedback arc set, NP-hard [H-13] | Domain-dependent: Purchase et al. 2002 found the domain (UML) changes which aesthetics matter [S] |
| Upward planarity | Planar and every edge points upward | Testing it is NP-hard in general (Garg & Tamassia 2001) [S, title only] | — |
| Stress | Σ w_ij(‖X_i−X_j‖−d_ij)² | Non-convex; majorization converges to a local minimum [H-12] | A proxy for "faithful" layouts; predicts 3D viewpoint preference [S] |
| Neighbourhood preservation | Overlap between graph neighbours and geometric k-nearest neighbours | tsNET targets it [S] | — |
| Cluster separation | Clusters as separate regions; no overlap of cluster hulls | Constraint-based or compound layout | — |
| Orthogonality | Edges axis-aligned; nodes on a grid | TSM | UML preference studies [S]; HOLA ("gridiness") [S] |
| Monotone paths | Directed paths are monotone in y | Satisfied by construction in layered layouts | — |
| Label legibility | No label overlaps; each label clearly belongs to one element | NP-hard [H-15] | Practical, little formal study [I] |
| Stability (mental map) | Node displacement between successive layouts; preserved orthogonal order | Conflicts with the readability of each layout [H-12] | Contested: Archambault, Purchase, Pinaud 2011 found little effect on error rate or time; Archambault & Purchase 2012 found it helps users orient [S] |
| Computational cost | Time and memory | — | — |

**Summary of the human-factors evidence [S, plus I for the synthesis]:**
- Crossings are the robust finding.
- Bends and continuity are next.
- Symmetry and uniform edge length are weakly supported.
- Which criterion matters depends on the task (path tracing, cluster finding, overview) and on the domain.
- Most studies use small abstract graphs. Generalising from them is an inference.

## 3. 3D

**What changes.**
- Every graph has a crossing-free straight-line drawing on the 3D grid, with Θ(n³) volume for complete graphs via the moment curve (Cohen et al.) [H-14].
- Crossing counts are therefore replaced by:
  - volume, bends and edge separation, in the theoretical work [H-14];
  - occlusion and depth ambiguity, in practice.
- 3D orthogonal point drawings exist only up to degree 6. Minimising volume, bends or total length is NP-hard (Eades, Symvonis, Whitesides) [H-14]. Upward 3D drawings exist (for example, n×2×2n with 2 bends for any DAG) [H-14].

**Evidence for 3D.**
- Ware & Franck 1996: head-coupled stereo about tripled the graph size people could comprehend. Motion contributed more than stereo [S; the ratios come from an OCR copy].
- Ware & Mitchell 2005/2008: with stereo and motion on a high-resolution display, observers traced paths in graphs of 333 nodes and more. One listing claims about 1000 nodes at under 10% error; this is secondhand and was not verified [S].

**Evidence against 3D.**
- Munzner's rule "no unjustified 3D": occlusion, perspective distortion of size encodings, and the cost of navigating. Networks are named as especially risky [S, lecture slides].
- Inference [I]: the benefits above depend on motion and stereo. A static SVG projection of a 3D layout loses most of them.

**Criteria specific to 3D.**
- Occlusion of nodes and edges, and choosing the best viewpoint. A 2025 study found stress, crossings, Gabriel ratio and edge–node overlap of the 2D projection predicted which viewpoints users preferred [S].
- Depth layering.
- Using the third axis for an attribute such as time, hierarchy level or version [I].

**Families that extend to 3D.**
- Force-directed and stress methods carry over directly: Fruchterman–Reingold and Kamada–Kawai are stated for 2D and 3D, and Cruz & Twarog took Davidson–Harel to 3D [H-12].
- Layered layout extends with several 2D layers stacked in depth [I].
- 3D orthogonal grid drawing [H-14].
- Hyperbolic layouts such as Munzner's H3 [I, not checked].

## 4. blueprint's intended uses: options and tradeoffs

On integer arithmetic [I]:
- **Fits integers well.**
  - Layering, including network simplex, which is an integer program whose LP has integral solutions.
  - Barycenter comparison, by comparing Σpos/deg through cross-multiplication.
  - The median heuristic.
  - Brandes–Köpf: block compaction is longest paths over integers; the average median needs a ×2 scale.
  - Min-cost flow and orthogonal compaction.
  - Grid routing with A*.
  - Label dummy nodes.
- **Needs fixed-point arithmetic and more care.** Force-directed and stress methods: square roots, division, convergence tests. Feasible with scaled integers.
- **Impractical at this scale.** Spectral layout (eigensolvers), tsNET/UMAP, and the full TSM pipeline (planarization plus embedding). OGDF-scale code; thousands of lines.

| Use | Families the literature points to | Tradeoffs | Size estimate [I] |
|---|---|---|---|
| Module dependency graphs | Layered; first collapse strongly connected components or show them as clusters; optional transitive reduction. A matrix (DSM) for dense cases. | Layered shows layering of the architecture. A matrix scales better but makes paths harder to read. | Upgrading the current pipeline (several sweeps + Brandes–Köpf + network simplex): a few hundred lines |
| Call graphs | Layered with SCCs (recursion) as compound nodes; compound grouping by module | Recursion makes cycle removal arbitrary; fan-in to hubs clutters | Same as above; compound layout adds a lot |
| Control-flow graphs | Layered with DFS back edges (loops), so the reversed edges are exactly the loop back-edges; orthogonal routing is common in CFG viewers [I] | Direction is semantically meaningful, so layered is natural; long back edges need routing at the side (which blueprint already does) | Layered + simple orthogonal routing: a few hundred lines |
| State machines | Layered (as `dot` does) with label dummy nodes; circular for small cyclic machines; force/stress when there is no start state | Edge labels and self-loops dominate readability; label nodes add height | Label dummies: under 100 lines on top of layered |
| Algorithm visualisations | Trees: Reingold–Tilford or Walker/Buchheim. Arrays and lists: fixed layouts. Animation: stability constraints (pinning) | Tidy trees look standard but waste aspect ratio [H-5]; a mental map is needed for step-by-step frames (evidence contested) | Reingold–Tilford: about 100–200 lines |
| Alloy-like instances | Stress or force-directed (relations are often undirected or cyclic); layered when one relation is a natural order (`next`, `parent`); compound boxes by signature; per-relation colours or small multiples; matrices for dense relations | Layered inflates reversed edges on cyclic relations; force layouts lose direction and vary from run to run; constraint-based (stress + "edges of relation R point down") is the middle option | Stress majorization with fixed-point arithmetic, for under 100 nodes (O(n²) memory is fine): perhaps 200–300 lines; constraint projection is more |
| Later 3D views | Force/stress in 3D; layered with depth as an attribute such as time or version | Value depends on interactive rotation, not a static SVG | Stress extends to 3D trivially |

**Weakness-to-fix map** (from the sources, not a recommendation):

| Weakness | Fix from the literature |
|---|---|
| Avoidable crossings | Repeated down and up sweeps, then greedy switch [H-13] |
| Nodes not under their parents | Brandes–Köpf, or network simplex on x [H-13] |
| Overlapping parallel edges and labels | Ports, nudging, label dummy nodes (`dot`, ELK) [S] |
| No left-to-right option | Swap the axes after layout, accounting for label sizes. dagre and ELK offer `rankdir` / `Direction` [S] |

## 5. Sources consulted

**Handbook chapters** (PDFs read in full text):
- Chapter 12, force-directed (Kobourov): https://cs.brown.edu/people/rtamassi/gdhandbook/chapters/force-directed.pdf
- Chapter 13, hierarchical (Healy & Nikolov): https://cs.brown.edu/people/rtamassi/gdhandbook/chapters/hierarchical.pdf
- Chapter 14, 3D (Dujmović & Whitesides): https://cs.brown.edu/people/rtamassi/gdhandbook/chapters/3d.pdf
- Chapter 15, labelling (Tollis & Kakoulis): https://cs.brown.edu/people/rtamassi/gdhandbook/chapters/labeling.pdf
- Chapter 5, trees (Rusu): https://cs.brown.edu/people/rtamassi/gdhandbook/chapters/trees.pdf
- Chapter 7, orthogonal (Duncan & Goodrich): https://cs.brown.edu/people/rtamassi/gdhandbook/chapters/orthogonal.pdf
- Chapters 2 and 9 (crossings, circular) were downloaded but only skimmed.
- Chapter index: https://cs.brown.edu/people/rtamassi/gdhandbook/

**Layered layout and tools**
- Purchase 1997: https://link.springer.com/doi/10.1007/3-540-63938-1_67
- Purchase et al. 2002, empirical study: https://eprints.gla.ac.uk/35821
- Purchase et al., UML preference study: https://jgaa.info/index.php/jgaa/article/view/paper54
- Brandes–Köpf erratum: https://arxiv.org/abs/2008.01252
- Brandes–Köpf original: https://link.springer.com/doi/10.1007/3-540-45848-4_3
- Gansner et al. 1993 (dot), via patent US4953106: https://patents.google.com/patent/US4953106A
- Graphviz `rank.c` (edge labels): https://archive.graphviz.org/Archive/development/doxygen/html/rank_8c_source.html
- dot guide: https://graphviz.org/pdf/dotguide.pdf
- sfdp: https://graphviz.org/docs/layouts/sfdp/
- ELK Layered: https://eclipse.dev/elk/reference/algorithms/org-eclipse-elk-layered.html
- dagre wiki: https://github.com/dagrejs/dagre/wiki
- WebCola: https://github.com/tgdwyer/WebCola
- Two-layer crossing hardness (Jünger & Mutzel): https://jgaa-v4.cs.brown.edu/index.php/jgaa/article/download/paper1/2965

**Force-directed, stress, spectral and other layout families**
- Stress majorization (GKN 2004): https://www.graphviz.org/documentation/GKN04.pdf
- Brandes & Pich: https://link.springer.com/doi/10.1007/978-3-642-00219-9_21
- FM³: https://link.springer.com/content/pdf/10.1007/978-3-540-31843-9_29.pdf
- FM³ running-time bound (TopoLayout tech report): https://www.cs.ubc.ca/sites/default/files/tr/2005/TR-2005-30_0.pdf
- Koren, spectral: https://www.math.ucdavis.edu/~saito/data/acha.read.w12/koren-graph-drawing.pdf
- tsNET: https://webspace.science.uu.nl/~telea001/uploads/PAPERS/EuroVis17/paper.pdf
- IPSep-CoLa (Graphviz implementation): https://sources.debian.org/src/graphviz/14.0.5-2/lib/neatogen/constrained_majorization_ipsep.c
- Holten 2006: https://research.tue.nl/nl/publications/hierarchical-edge-bundles-visualization-of-adjacency-relations-in/
- Tamassia / bend minimisation summary: https://www.wikipedia.org/wiki/Bend_minimization
- Bend minimisation, recent paper: https://arxiv.org/pdf/1804.05813
- HOLA: https://ialab.it.monash.edu/~dwyer/papers/hola2015.pdf

**Human-factors studies**
- Huang, crossing angles: https://figshare.utas.edu.au/articles/journal_contribution/Larger_crossing_angles_make_graphs_easier_to_read/22912889/1
- Huang, eye tracking: https://arxiv.org/abs/0810.4431
- Ware et al. 2002: https://research.monash.edu/en/publications/cognitive-measurements-of-graph-aesthetics/
- Ghoniem et al. 2004: https://ieeexplore.ieee.org/document/1382886
- Matrix vs node-link, large online study: https://www.cambridge.org/core/journals/network-science/article/understanding-nodelink-and-matrix-visualizations-of-networks-a-largescale-online-experiment/C293136C4761F09D4C2C328E2BC19287
- Misue et al. 1995: https://typeset.io/papers/layout-adjustment-and-the-mental-map-36y8o59qtx
- Archambault, Purchase, Pinaud 2011: https://pubmed.ncbi.nlm.nih.gov/20498503/

**3D**
- Ware & Franck 1996: https://scholars.unh.edu/ccom/939 and https://cs.brown.edu/courses/cs237/2000/1999/ware.pdf
- Ware & Mitchell 2008: https://scholars.unh.edu/ccom/467
- Ware & Mitchell 2005: https://scholars.unh.edu/ccom/355
- Munzner, rules of thumb: https://www.cs.ubc.ca/~tmm/courses/436V-20/slides/rulesofthumb.pdf
- 3D viewpoints (GD 2025): https://drops.dagstuhl.de/storage/00lipics/lipics-vol357-gd2025/html/LIPIcs.GD.2025.37/LIPIcs.GD.2025.37.html
- Viewpoint optimisation: https://arxiv.org/abs/2506.09212

**Not verified against a source (treat as the agent's claims)**
- Spectral layouts collapse on sparse graphs.
- Symmetry NP-hardness; circular-layout crossing hardness (H-9 not read).
- Barnes–Hut and adaptive cooling details in sfdp.
- Which algorithm Alloy's visualizer uses: not found.
- The ~1000-node figure for Ware & Mitchell 2008 (secondhand).
- That Brandes & Pich's recommended pair is classical scaling then majorization.
- H3 / hyperbolic 3D.
- libcola / libavoid details.
- CFG viewers favouring orthogonal routing.
- DSMs in software engineering.
- Every line-count estimate and integer-arithmetic feasibility judgement.
- Not read directly: Sugiyama 1981, the full text of Gansner 1993, Fruchterman–Reingold, Kamada–Kawai, Reingold–Tilford, Walker, Buchheim. Their claims come via the Handbook chapters.
