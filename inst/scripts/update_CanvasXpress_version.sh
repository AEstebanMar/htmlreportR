#! /usr/bin/env bash


## Run this to update CvX version in htmlreportR. It is up here
## because this should _never_ be distributed with the package.

source ~soft_bio_267/initializes/init_R

css_path=../js/canvasXpress.css
js_path=../js/canvasXpress.min.js


rm $css_path
rm $js_path.gz

wget https://www.canvasxpress.org/dist/canvasXpress.css -O $css_path
wget https://www.canvasxpress.org/dist/canvasXpress.min.js -O $js_path

version=`grep -oP 'CanvasXpress \K[0-9]+\.[0-9]+' $js_path | head -n 1`
echo $version

compress_file.R -i $js_path
rm $js_path
git add $js_path.gz
git add $css_path
git commit -m "Updated to CanvasXpress version $version"
git push origin devel

