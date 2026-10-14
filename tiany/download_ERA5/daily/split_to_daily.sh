#!/usr/bin/bash

infile=$1

for day in $(wgrib "$infile" | \
    awk -F: '{print $3}' | cut -c3-8 | sort -u)
do
    # day:  900227
   yy=${day:0:2}

if [[ $yy > 89 ]]; then
    fullday="19${day}"
else
    fullday="20${day}"
fi

year=${fullday:0:4}
mkdir $year

    echo "Processing $fullday"
    wgrib "$infile" | grep "d=$day" | \
        wgrib "$infile" -i -grib -o "$year/${fullday}.grib"
done
