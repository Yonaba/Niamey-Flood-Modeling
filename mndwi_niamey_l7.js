// -----------------------------
// AOI
// -----------------------------
var aoi = ee.FeatureCollection("projects/ee-ryonaba/assets/aoi_niamey");
var roi = aoi.geometry();


// -----------------------------
// FLOOD DATE
// -----------------------------
var floodDate = '2012-08-22';

var start = ee.Date(floodDate).advance(-10,'day');
var end   = ee.Date(floodDate).advance(30,'day');


// -----------------------------
// LANDSAT 7 COLLECTION
// -----------------------------
var landsat = ee.ImageCollection('LANDSAT/LE07/C02/T1_L2')
  .filterBounds(roi)
  .filterDate(start,end)
  .filter(ee.Filter.lt('CLOUD_COVER',40));


// -----------------------------
// SELECT IMAGES COVERING AOI
// -----------------------------
var roiArea = roi.area();

var withCoverage = landsat.map(function(img){
  
  var inter = img.geometry().intersection(roi,1).area();
  var cover = inter.divide(roiArea);
  
  return img.set('coverage',cover);
});

var selected = withCoverage
  .filter(ee.Filter.gt('coverage',0))
  .sort('CLOUD_COVER');


// -----------------------------
// MEDIAN COMPOSITE
// -----------------------------
var composite = selected.median();


// -----------------------------
// SCALE REFLECTANCE
// -----------------------------
var optical = composite.select('SR_B.*')
  .multiply(0.0000275)
  .add(-0.2);


// -----------------------------
// INDICES (Landsat 7)
// -----------------------------
var green = optical.select('SR_B2');
var nir   = optical.select('SR_B4');
var swir1 = optical.select('SR_B5');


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
var flood_mndwi = mndwi.gt(0.0).selfMask();
var flood_ndfi  = ndfi.gt(0.2).selfMask();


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
// IMAGE DATE
// -----------------------------
var firstImg = ee.Image(selected.first());
var imgDate = ee.Date(firstImg.get('system:time_start')).format('YYYY-MM-dd');

print('Image date used:', imgDate);

// -----------------------------
// EXPORT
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

