cd /home/alexander/data/observations/ghcn-daily/metadata

#### Station lists document ####
# This file is not required because it does not provide useful information beyond what 
# any others do
# wget https://www.ncei.noaa.gov/data/daily-summaries/doc/ghcnd-stations.txt

#### Station inventory document ####
# Provides record lengths for individual variables
wget https://www.ncei.noaa.gov/pub/data/ghcn/daily/ghcnd-inventory.txt

echo "ghcnd_id|lat|lon|variable|begin_date|end_date" > ghcnd_inventory.psv

awk '{sep = "|"; print substr($0,1,11),sep,substr($0,13,8),sep,substr($0,24,7),sep,substr($0,32,4),sep,substr($0,37,4),sep,substr($0,42,4)}' ghcnd-inventory.txt >> ghcnd_inventory.psv

rm ghcnd-inventory.txt

#### MSHR Station History Report ####
wget https://www.ncdc.noaa.gov/homr/file/mshr_enhanced.txt.zip
unzip mshr_enhanced.txt.zip
rm mshr_enhanced.txt.zip

echo "begin_date|end_date|station_status|ghcnd_id|name_principle|name_principle_short|state|county|elev_ground|lat|lon|lat_lon_precision|relocation|platform" > mshr_enhanced.psv

awk '{sep = "|"; print substr($0,33,8),sep,substr($0,42,8),sep,substr($0,51,20),sep,substr($0,240,20),sep,substr($0,261,100),sep,substr($0,362,30),sep,substr($0,779,10),sep,substr($0,790,50),sep,substr($0, 990,40),sep,substr($0,1300,20),sep,substr($0,1321,20),sep,substr($0,1342,10),sep,substr($0,1353,62),sep,substr($0,1474,100)}' mshr_enhanced_*.txt >> mshr_enhanced.psv

# 2025-06-16 not removing file anymore in case we cannot access it anymore
#rm mshr_enhanced_*.txt
