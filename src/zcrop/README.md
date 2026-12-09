# Table of Contents
1. [Description](#description)
2. [Usage](#usage)
3. [Examples](#examples)
4. [Using the newly defined subdomain in pgsm](#using-the-newly-defined-subdomain-in-pgsm)


# Description

zcrop is a '^^' and '>>' records cropping tool

Most model grid are defined on a Z grid, which is defined by 2 special std
file records : ”>>” and “^^”. These records define the X and Y axes that
position the grid points on a standard reference grid. These axes are used
when the spacing between the grid points is not constant, or when the points
cannot be positioned with enough precision. This is the case for a lat-lon
grid (grid type 'L') for which the grid spacing would be 0.007 degrees; the
current encoding scheme only allows a precision up to 0.01 deg.

It is sometimes desirable to extract a sub-window of a Z grid, while
preserving the original properties of the source grid. This subwindow can be
defined by selecting a subset of the “^^” and ”>>” records.

This operation used to be cumbersome, as the only means to perform this
operation is:
- through a FORTRAN program,
- or by converting the “^^” and ”>>” records in ASCII format, trim the
contents of the axes, and reconvert the edited file back to STD format.

The “zcrop” utility answers this need. It takes as input a set of positional
records and produces as output a new set of positional records, defining a
subwindow of the original domain. The cropped region can be defined as a set
of grid indexes, or as a set of real values.

# Usage

```bash
 ./zcrop
     -SRC [void:void]
     -DST [void:void]
     -IP1 [-99:-99]
     -IP2 [-99:-99]
     -IP3 [-99:-99]
     -IMIN [-99:-99]
     -IMAX [-99:-99]
     -JMIN [-99:-99]
     -JMAX [-99:-99]
     -XMIN [-99.0:-99.0]
     -XMAX [-99.0:-99.0]
     -YMIN [-99.0:-99.0]
     -YMAX [-99.0:-99.0]
```

The options can be split in 4 types:
- input and output files
- new set of ip values defining the cropped grid
- subwindow defined by FORTRAN integer indexes
- subwindow defined by real axes values

## Input and output files

- The ”-src” option defines the source file (original domain)
- The ”-dst” option defines the output file (cropped domain)

## New set of ip values defining the cropped grid

Cropping the X and Y axes involves a compulsory alteration of the original
ip1, ip2 and ip3 values defining the source grid. The ”-ip1”, ”-ip2” and
”-ip3” allow the user to define custom values. If not invoked, a new set is
defined as “ip1”, “ip2” and “ip3+1”

## Subwindow defined by FORTRAN integer indexes

The subwindow defined by the rectangle (imin, jmin), (imax, jmax) can be set using

```bash
zcrop -src ... -dst ... -imin imin -jmin jmin -imax imax -jmax jmax
```

**Note**: imin and jmin do not represent the number of grid pts removed, but
rather the starting points. Hence, they cannot be set to 0 (for example, if
you do not wish to crop from the western/southern boundaries), otherwise you
will receive an error:

```bash
(ERROR)  invalid indexes : imin, jmin, imax, jmax           0           0        2230        1150
```

## Subwindow defined by real axes values

The subwindow defined by the rectangle (xmin, ymin), (xmax, ymax) can be set using

```bash
zcrop -src ... -dst ... -xmin xmin -ymin ymin -xmax xmax -ymax ymax
```

**Note**: before defining a subwindow in real coordinates, the user must know
the range of the values stored in the positional records, otherwise
unpredictable results are expected.

Also one must be careful about the values chosen… when using very precise
floating values… For example, suppose that a dump from fst2xml shows an axis
value of **275.4**. If a user wants to set the first grid point of the subdomain
to this value, it is possible that this point gets excluded because this
number (**275.4**) was internally translated on the command line as **275.4002**
while the stored axis value is **275.3999**. In that case a slightly lower value
(**275.3**), or a value halfway between this grid point and the first axis value
to the left would give more reliable results.

# Examples

Let the source grid be a GEM global grid (801×600).

## Example 1

Copying the positional records

```bash
zcrop -src $2007103100_000 -dst ~/axay_global_model.fst
```

This command extracts the 1st positional records from the source file and writes them in the output file.

This is equivalent to using **editfst** with

```bash
desire(-1, ['^^','>>'], -1, -1, -1, -1, -1)
```

or using **pgsm** with:

```bash
sortie(std,100)
grille(tape1,-1,-1,-1)
end
```

## Example 2

A subgrid covering the Canada can be defined by the grid coordinates
(485,435) at the southwest point, and (690, 582) at the northeast point. The
physical values corresponding to this grid point are (lat=40.35,lon=217.8)
at the southwest point, and (lat=84.45, lon=310.05) at the northeast point.

- Using integer indices

```bash
zcrop -src 2007103100_000 -dst ~/gem_canada.fst 
-imin 485 -imax 690 -jmin 435 -jmax 582
```

- Using real indices, and altering the values of ip1, ip2, and ip3

```bash
zcrop -src 2007103100_000 -dst ~/gem_canada.fst 
–xmin 215.0 -xmax 310.0 -ymin 40.0 -ymax 85.0 -ip3 2 -ip1 417 -ip2 1000
```

To enter negative values put a '=' before the sign of the value in this
example we want the Y axis to go from **LAT -40** to **LAT -20** ie -xmin 215.0
-xmax 310.0 -ymin =-40.0 -ymax=-20.0

The cropped domain (full grid):

<img style="float: left; margin-left: 10px;" src="img/ZcropImage1.png">


The cropped domain mapped on a 720×360 global grid:

<img style="float: left; margin-left: 10px;" src="img/ZcropImage2.png">

The cropped domain mapped on a PS grid:

<img style="float: left; margin-left: 10px;" src="img/ZcropImage3.png">


# Using the newly defined subdomain in pgsm

There are a few ways to use the newly defined subdomain to interpolate
values from the source grid to the cropped grid.

- Method 1: Use the cropped axes file as the first input file

```bash
pgsm -iment cropped_axis source_file -ozsrt cropped_file << FINPGSM
sortie(std,100)
grille(tape1,-1,-1,-1)
setintx(voisin)
heure(tout)
champ(tout,tout)
champ(uv,  tout)
end
FINPGSM
```

- Method 2: Create the output file as a copy from the cropped axes file

```bash
cp cropped_axis cropped_file
pgsm -iment source_file -ozsrt cropped_file << FINPGSM
sortie(std,100)
grille(tape2,-1,-1,-1)
setintx(voisin)
heure(tout)
champ(tout,tout)
champ(uv,  tout)
end
FINPGSM
```
