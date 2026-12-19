#!/bin/bash

# Download the V08A's replacement V08B.

# Usage: ./get_V08B.sh F17_file_list.txt
# Example: 
#  ./get_V08B.sh /data1/youy/trend/step3-data/F17/F17_file_list.txt

# Sample file list
# $ head /data1/youy/trend/step3-data/F17/F17_file_list.txt
#2A-CLIM-PA.F17.SSMIS.GPROFNNv1.20061215-S124157-E142353.000580.V08A.nc.mat
#2A-CLIM-PA.F17.SSMIS.GPROFNNv1.20061215-S174748-E192944.000583.V08A.nc.mat
#2A-CLIM-PA.F17.SSMIS.GPROFNNv1.20061216-S072323-E090519.000591.V08A.nc.mat
#2A-CLIM-PA.F17.SSMIS.GPROFNNv1.20061216-S122914-E141110.000594.V08A.nc.mat
#2A-CLIM-PA.F17.SSMIS.GPROFNNv1.20061216-S191702-E205858.000598.V08A.nc.mat
#


if [ $# -ne 1 ]; then
    echo "Usage: $0 <file_list.txt>"
    exit 1
fi

input_file="$1"
sat_name=`basename $input_file |cut -d_ -f1`
output_dir=/data2/tiany/V08B/$sat_name

nfiles_tobe=`cat $input_file |wc -l`

mkdir -p $output_dir
mkdir -p $output_dir/logs

if [ ! -f "$input_file" ]; then
    echo "Error: File not found: $input_file"
    exit 1
fi

# sample file
# https://arthurhouhttps.pps.eosdis.nasa.gov/gpmdata/2006/12/16/gprof/2A-CLIM.F17.SSMIS.GPROFNNv1.20061216-S122914-E141110.000594.V08B.nc

# do endless loop until all files are downloaded

#---------------------------------------------------------------------------------------
while true; do 
#---------------------------------------------------------------------------------------

base_url="https://arthurhouhttps.pps.eosdis.nasa.gov/gpmdata"

while IFS= read -r filename || [ -n "$filename" ]; do

    # Remove Windows carriage returns
    filename="${filename%$'\r'}"

    # Skip empty lines
    [ -z "$filename" ] && continue

    # Extract date (YYYYMMDD) from filename
    if [[ "$filename" =~ \.([0-9]{4})([0-9]{2})([0-9]{2})-S ]]; then
        year="${BASH_REMATCH[1]}"
        month="${BASH_REMATCH[2]}"
        day="${BASH_REMATCH[3]}"
    else
        echo "Warning: Cannot extract date: $filename" >&2
        continue
    fi

    # Convert V08A.nc.mat to V08B.nc
    new_filename="${filename%.V08A.nc.mat}.V08B.nc"
    new_filename="${new_filename/-PA/}" # 2A-CLIM-PA ---> 2A-CLIM

    # Construct URL
    url="${base_url}/${year}/${month}/${day}/gprof/${new_filename}"

    echo "downloading $url"

    # Only trying to download if the file is not there. 
    if [ ! -f "$output_dir/$new_filename" ]; then 

      wget -O $output_dir/$new_filename -o $output_dir/logs/download.log --user=youy@uncw.edu --password=youy@uncw.edu -r -np -nd $url 
      status=$?

      if [ $status -ne 0 ]; then
       echo "$(date '+%Y-%m-%d %H:%M:%S') | FAILED | status=$status | $new_filename" \
           >> "$output_dir/logs/downloads_status.log"

       # Remove incomplete or empty file
       rm -f "$output_dir/$new_filename"
      else
        echo "$(date '+%Y-%m-%d %H:%M:%S') | SUCCESS | status=$status | $new_filename" \
           >> "$output_dir/logs/downloads_status.log"
      fi
    fi 

done < "$input_file"

nfiles_downloaded=`ls $output_dir/2A-CLIM*.nc |wc -l`

#---------------------------------------------------------------------------------------
# Exit loop if complete
if (( nfiles_downloaded >= nfiles_tobe )); then
        break
fi

  echo "$nfiles_downloaded of $nfiles_tobe downloaded. Retrying in 60 seconds..."
  sleep 60

done
echo "Download $sat_name completed"
#---------------------------------------------------------------------------------------


