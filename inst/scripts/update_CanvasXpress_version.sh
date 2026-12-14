#! /usr/bin/env bash


## Run this to update CvX version in htmlreportR. It is up here
## because this should _never_ be distributed with the package.

source ~soft_bio_267/initializes/init_R

rm ../js/canvasXpress.css
rm ../js/canvasXpress.min.js.gz

wget https://www.canvasxpress.org/dist/canvasXpress.css -O ../js/canvasXpress.css
wget https://www.canvasxpress.org/dist/canvasXpress.min.js -O ../js/canvasXpress.min.js

version=`grep -oP 'CanvasXpress \K[0-9]+\.[0-9]+' src/py_report_html/js/canvasXpress.min.js | head -n 1`

compress_file.R -i ../js/canvasXpress.min.js
rm ../js/canvasXpress.min.js
git add ../js/canvasXpress.min.js.gz
git add ../js/canvasXpress.css
git commit -m 'Updated to CanvasXpress version $version'
git push origin devel

