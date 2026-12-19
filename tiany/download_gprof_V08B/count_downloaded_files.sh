#!/bin/bash

# 
# the script get_V08B.sh will keep checking each file that has not been downloaded, and only quits when all 
# the files are done. 
# 

echo -n "As of: "
date
echo
echo "V08B downloaded files location: /data2/tiany/V08B/"
echo 

echo "Sat	files_downloaded	total_files_expected"
echo "------------------------------------------------------" 
for sat in F17 F18 F10 F11 F13 F14; do
  nexp=`cat /data1/youy/trend/step3-data/$sat/${sat}_file_list.txt |wc -l` 
  ndld=`ls  /data2/tiany/V08B/$sat/*.nc |wc -l ` 
  echo "$sat	$ndld			$nexp"
done


