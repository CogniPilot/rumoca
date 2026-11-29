# Rumoca collision benchmark

Run this adapter in the [benchmark shell](../README.md#reproduce).

```sh
cargo xtask collision distance --engine rumoca
```

The adapter exports the checked fixture as an FMI 3 source FMU and
resolves the Float64 tensor input and scalar gap output from its
public manifest. Timing includes the FMI setter and getter.
