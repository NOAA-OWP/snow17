All notable changes to this project will be documented in this file.
We follow the [Semantic Versioning 2.0.0](http://semver.org/) format.


## x.y.z - YYYY-MM-DD

### Added

- 2022-02-15 incorporated code base run in NCAR SHARP which was originally obtained from NWS OH ~2013

### Deprecated

- Nothing.

### Removed

- Nothing.

### Fixed

- BMI `get_var_units` now returns `m` instead of `mm` for `sneqv` and `snowh`, matching the values returned by `get_value`. The values are unchanged. NextGen converts from the declared units when it passes values between modules, so a module that takes either variable as an input now receives values 1,000 times larger than before. Remove any workaround for the previous units.
