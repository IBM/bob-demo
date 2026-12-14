# Modernize a COBOL application on IBM Z

Sample application for the IBM Bob tutorial [Modernize a COBOL application on IBM Z with IBM Bob](https://bob.ibm.com/docs/ide/tutorials/cobol-modernization-with-ibm-z).

You use IBM Bob Premium Package for Z to take change request CR-FX-01 from analysis to a reviewed code change, keeping the application in COBOL on IBM Z:

1. **Analyze the code and find the defect** (Z Architect mode): build the local metadata repository, generate a data dictionary, map the program calls, and find the unchecked FX return fields in paragraph 4200 of `NET750.cbl`.
2. **Assess the impact** (Z Architect mode): run an impact analysis for CR-FX-01.
3. **Plan the change** (Z Architect mode): generate a modernization plan that stays in COBOL on z/OS.
4. **Implement the change and define its tests** (Z Code mode): make the FX provider configurable, stop payments with a failed rate from settling, and check the change with diagnostics and test cases.

## The sample application

`NET750.cbl` is the inbound payment controller of a fictional bank's payments system. It is an Enterprise COBOL program with CICS and Db2 that processes SWIFT, SEPA, Fedwire, BACS, and CHAPS payments. All bank names and identifiers are fictional.

The code is a synthetic sample built for analysis with Bob. It isn't meant to compile or run as is, and it contains known issues for you to find.

## Folder structure

| Path | Contents |
| --- | --- |
| `src/cobol/programs/` | NET750 and its subprograms, including the FX provider PMTFX |
| `src/cobol/copybooks/` | Copybooks, including `FXRATES.cpy` |
| `src/db2/ddl/` | Db2 table definitions and reference data |
| `src/jcl/` | Batch and CICS job control |
| `src/wtx/` | WebSphere Transformation Extender (WTX) maps |
| `solution/` | Reference solution for CR-FX-01, as a patch file |
| `zapp.yaml` | Z Open Editor configuration |

The code in `src/` is the original code, before the change. To compare your result with the reference solution, refer to [`solution/README.md`](solution/README.md).

## Prerequisites

- IBM Bob IDE
- IBM Bob Premium Package for Z, version 3.1.10 or later, with Zowe Explorer and Z Open Editor

Open this folder, not the repository root, as the workspace in Bob, so that Bob finds `zapp.yaml` and writes its files here.

## Generated files

Bob writes its local metadata to `.bobz/` and the data dictionary to `bobz/DD.json`. `.gitignore` excludes both.

## Acknowledgments

This sample is based on a guide by Mohamed Elobeid, with contributions and review from Ela Dixit and Bindu Umesh. The guide was produced as part of the IBM Open Innovation Community initiative.
