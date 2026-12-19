#!/bin/bash

# 
# the script get_V08B.sh will keep checking each file that has not been downloaded, and only quits when all 
# the files are done. 

for sat in F17 F18 F10 F11 F13 F14; do
  nohup ./get_V08B.sh /data1/youy/trend/step3-data/$sat/${sat}_file_list.txt > log.${sat}.txt 2>&1 &
done


