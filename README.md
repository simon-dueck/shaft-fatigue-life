# shaft-fatigue-life
Numerically analyze shaft fatigue life under variable loading in F# Interactive

Initial function implementation, only confident in Gerber equation and Basquin relation currently

## to-do

* Check math for Neuber and Ramberg-Osgood formulas
* Test numerical methods to solve Ramberg-Osgood equation reliably
* Driver function to combine Miner's rule with calculated fatigue cycles and tested load cases
* Solver to determine optimal shaft size for given life
* Use experimental load data
    * Read raw torque load data, and smooth out slightly
    * Rainflow counting
* Add modifiers to account for u-joint angle load fluctuations
