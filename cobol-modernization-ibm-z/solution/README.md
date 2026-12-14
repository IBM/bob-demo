# CR-FX-01 reference solution

`CR-FX-01.patch` contains the change that IBM Bob made for CR-FX-01 in the tutorial. The files in `src/` are the original code, before the change, so that you can follow the tutorial from the start.

To check or apply the patch, run the following commands from the `cobol-modernization-ibm-z` folder:

```bash
git apply --check solution/CR-FX-01.patch
git apply solution/CR-FX-01.patch
```

The first command checks that the patch applies. The second applies it.

The patch changes two files:

- `src/cobol/copybooks/FXRATES.cpy`: adds `WS-FX-PROVIDER-NAME` and `WS-FX-PROVIDER-DEFAULT`.
- `src/cobol/programs/NET750.cbl`: changes paragraph 4200-INVOKE-FX-CONVERSION only.
