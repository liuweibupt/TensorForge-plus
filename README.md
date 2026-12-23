# TensorForge+: Component-Aware Design Space Exploration of Multi-Precision Tensor Cores

TensorForge+ extends the [ICCAD 2026 TensorForge baseline](https://github.com/liuweibupt/TensorForge) with independent sharing decisions inside a processing element (PE). Generate RTL, replay held-out design decisions against the 22 nm measurements, or explore the trade-offs in a [static dashboard](site/index.html).

## Key results

- **Stage-level binding.** The four letters in a binding select alignment, reduction, normalization and accumulation, in order. D dedicates hardware to each mode. F shares Posit8 and FP8 while keeping INT8 separate. U shares all three. Sharing only alignment (`UDDD`) saves 44.6–50.1% area versus `DDDD` over K = 16, 32 and 64 with clock gating.
- **Surrogate Pareto screening.** Predict area and power from the other array shape. Retain every nondominated candidate, then compare the retained designs using measured switching activity. Regret is excess power relative to the lowest observed power under the same shape, delivery network and activity.
- **Input assembly.** UINT8 bit-plane schedules trade lane count for throughput. For Posit8 at one bit per word per cycle, eight lanes and 1.41 GHz, assembling words in place saves **14.9% area** versus a separate queue. Energy falls **46.5%** when 16 consecutive dots reuse B.
- **Operand delivery.** TBS-g forwards operands between groups and broadcasts within each local g × g group. Compare four group sizes against broadcast, mixed and systolic networks on seven shapes. Movement costs exclude routed wire load.

| Power selection across 30 array comparisons | Candidates checked | Minima recovered | Worst regret |
| --- | ---: | ---: | ---: |
| Predicted Pareto front | 35/90 | 27/30 | 0.805% |
| Predicted Top-1 | 30/90 | 24/30 | 7.391% |
| Fixed UUUU | 30/90 | 25/30 | 1.545% |

![Array power regret after activity changes and surrogate selection](img/tcad_policy_transfer.png)

## Quick start

Run from the repository root with Python 3.10 or newer. Screening uses the standard library.

```sh
python3 screening/tensorforge_plus_components.py
python3 screening/tensorforge_plus_execution_axes.py
python3 screening/tensorforge_plus_execution_screen.py
python3 screening/dse_decision_eval.py
python3 -m http.server 8000 --bind 127.0.0.1
```

Open [localhost:8000](http://127.0.0.1:8000/) or open `site/index.html` directly. The site reads a bundled JSON snapshot and needs no API. Choose a binding, change the activity profile before and after tapeout, compare buffer schedules or limit direct PE fanout.

The first two scripts enumerate 729 symbolic six-stage policies and 1,336 execution contracts. The measured PE sweep varies four post-product stages. The execution screen checks decoder and UINT8 timing and throughput. The decision replay holds out one K or array shape at a time and recomputes 203 predictions across 47 comparisons.

To save the manifests and replay results or rebuild the site snapshot, run the following commands.

```sh
python3 screening/tensorforge_plus_components.py --output build/components.jsonl
python3 screening/tensorforge_plus_execution_axes.py --output build/contracts.jsonl
python3 screening/tensorforge_plus_execution_screen.py --output-dir build
python3 screening/dse_decision_eval.py --output build
python3 screening/build_site.py
```

## Verification

The release audit uses Node.js 18+ and Python's `html5lib`. The RTL tests use Icarus Verilog with `vvp` and `pytest`. The binding sweep also needs JDK 17 and curl. The included Mill 0.11.8 launcher resolves Scala 2.13.15, Chisel 6.6.0 and firtool on first use.

```sh
python3 -m pip install html5lib pytest
python3 tests/audit_release.py
python3 tests/verify_rtl.py
python3 tests/verify_bindings.py
```

The audit checks filenames and bytes, reviewed baseline and figure hashes, data and web syntax, screening results and snapshot freshness. Run it on the distribution tree before generating local build products. The RTL tests use temporary directories. They check arithmetic, stalls, reset, input storage and slot switching. The binding test generates all 39 measured PEs, checks cycle-by-cycle Scala reference vectors in Icarus and exercises six K = 16 encoder combinations.

To generate reusable SystemVerilog in `RTL/component_binding/generated/`, run the following commands separately from the tests.

```sh
cd RTL/component_binding
./mill --no-server DotProduct.run --component-reuse
./mill --no-server DotProduct.run --movement-scaling-arrays --movement-shape=4x4 --movement-topology=broadcast
```

See [Generator.scala](RTL/component_binding/scala/Generator.scala) for the remaining targets. Compile each generated or baseline top separately because different designs can reuse module names.

## Repository contents

| Path | Contents |
| --- | --- |
| [RTL/baseline](RTL/baseline/) | 596 compute units and 97 arrays from TensorForge revision `1acf672` |
| [RTL/component_binding](RTL/component_binding/) | Chisel generator, reference models, SV encoders and [Posit attribution](RTL/component_binding/THIRD_PARTY.md) |
| [RTL/bitserial_and_posit8](RTL/bitserial_and_posit8/) | UINT8 dots, Posit8 queue and in-place buffers, streaming slots with inferred storage |
| [screening/data](screening/data/) | Measurement tables, activity transfer summaries, held-out predictions and archived runtimes |
| [screening](screening/) | Strategy enumeration, rate and timing filters, Pareto evaluation and site builder |
| [site](site/) · [img](img/) | Offline explorer and paper figures |
| [tests](tests/) | Release audit and RTL verification runners |

The [PE ablation figure](img/tcad_component_reuse_ablation.png) includes a separate cross-node PE reference marked with an asterisk. The interactive results use only the 22 nm tables. [Dot costs](img/tcad_dot_costs.png) and [delivery overhead](img/tcad_movement_square_tradeoff.png) show how the comparisons change with input width and array shape.
