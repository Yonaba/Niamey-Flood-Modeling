// -----------------------------
// AOI
// -----------------------------
var aoi = ee.FeatureCollection("projects/ee-ryonaba/assets/aoi_niamey");
var roi = aoi.geometry();


// -----------------------------
// FLOOD DATE
// -----------------------------
var floodDate = '2020-09-07';

var start = ee.Date(floodDate).advance(-5,'day');
var end   = ee.Date(floodDate).advance(10,'day');


// -----------------------------
// LANDSAT COLLECTION
// -----------------------------
var landsat = ee.ImageCollection('LANDSAT/LC08/C02/T1_L2')
  .filterBounds(roi)
  .filterDate(start,end)
  .filter(ee.Filter.lt('CLOUD_COVER',20));


// -----------------------------
// SELECT IMAGES COVERING AOI
// -----------------------------
var roiArea = roi.area();

var withCoverage = landsat.map(function(img){
  
  var inter = img.geometry().intersection(roi,1).area();
  var cover = inter.divide(roiArea);
  
  return img.set('coverage',cover);
});


// keep images intersecting AOI
var selected = withCoverage
  .filter(ee.Filter.gt('coverage',0))
  .sort('CLOUD_COVER');


// mosaic if several scenes
var mosaic = selected.mosaic();


// -----------------------------
// SCALE REFLECTANCE
// -----------------------------
var optical = mosaic.select('SR_B.*')
  .multiply(0.0000275)
  .add(-0.2);


// -----------------------------
// INDICES
// -----------------------------
var green = optical.select('SR_B3');
var nir   = optical.select('SR_B5');
var swir1 = optical.select('SR_B6');


// MNDWI
var mndwi = green.subtract(swir1)
  .divide(green.add(swir1))
  .rename('MNDWI');


// NDFI
var ndfi = nir.subtract(swir1)
  .divide(nir.add(swir1))
  .rename('NDFI');


// -----------------------------
// FLOOD MASKS
// -----------------------------
var flood_mndwi = mndwi.gt(0.01).selfMask();
var flood_ndfi  = ndfi.gt(0.01).selfMask();


// -----------------------------
// DISPLAY
// -----------------------------
Map.centerObject(aoi,11);

Map.addLayer(flood_mndwi.clip(roi),
  {palette:['blue']},
  'Flood MNDWI');

Map.addLayer(flood_ndfi.clip(roi),
  {palette:['red']},
  'Flood NDFI');
  
// -----------------------------
// GET DATE OF IMAGE USED
// -----------------------------
var firstImg = ee.Image(selected.first());
var imgDate = ee.Date(firstImg.get('system:time_start')).format('YYYY-MM-dd');

print('Image date used:', imgDate);


// -----------------------------
// EXPORT MNDWI FLOOD MAP
// -----------------------------
imgDate.evaluate(function(d){

  Export.image.toDrive({
    image: flood_mndwi.clip(roi),
    description: 'Flood_MNDWI_' + d,
    fileNamePrefix: 'Flood_MNDWI_' + d,
    region: roi,
    scale: 30,
    maxPixels: 1e13
  });

});