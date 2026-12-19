#! /usr/bin/bash
# modified from: /data2/satellites/zz_download_gprof/get_gprof_v2-2025.sh

# Automatically download gprof data. 
# Change start and end date: 
#--------------------------------------
start_day=20130709
#end_day=20251231
end_day=20130709
#end_day=20211231
#--------------------------------------

ssec=`date -d "$start_day" +%s`
esec=`date -d "$end_day" +%s`

nday=`awk "BEGIN{ print ($esec-$ssec)/(24*60*60) }"`

echo $nday
mkdir logs

# download every day
for day in `seq 0 $nday`; do 
 web_date=`date -d "$start_day + $day day" +%Y/%m/%d` 
 local_date=`date -d "$start_day + $day day" +%Y%m%d` 
 echo $web_date, $local_date

 mkdir -p $local_date/gprof 

while true; do
 #get index file for the day
 wget -O logs/index.${local_date}.txt -o logs/${local_date}.log  --user=youy@uncw.edu --password=youy@uncw.edu -r -np -nd https://arthurhouhttps.pps.eosdis.nasa.gov/gpmdata/$web_date/gprof/
  status=$?
  if [ $status -eq 4 ]; then
    echo Network issue ...
    sleep 2 # wait a bit to retry
  else
   break
  fi
done


 # parse file names
grep 2A-CLIM logs/index.${local_date}.txt |grep -Po 'href="\K(.*?)(?=">)' |while read hdf5; do
#grep 2A logs/index.${local_date}.txt |grep -Po 'href="\K(.*?)(?=">)' |while read hdf5; do
   echo Downloading $hdf5

  while true; do
    wget -O $local_date/gprof/$hdf5 -o logs/download_${hdf5}.log --user=youy@uncw.edu --password=youy@uncw.edu -r -np -nd https://arthurhouhttps.pps.eosdis.nasa.gov/gpmdata/$web_date/gprof/$hdf5
  status=$?
  if [ $status -eq 4 ]; then
    echo Network issue ...
    sleep 2 # wait a bit to retry
  else
   break
  fi

 done

done

done


exit

