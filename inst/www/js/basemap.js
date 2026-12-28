// Vector basemap support for the Leaflet maps.
//
// OpenFreeMap serves vector tiles, which Leaflet cannot draw by itself. The
// maplibre-gl-leaflet plugin renders them with MapLibre GL inside a regular
// Leaflet layer. This file exposes that layer to R as the "addVectorBaseMap"
// method called by addBaseMaps() in R/utils-map.R.
(function() {
  // Adapts the plugin's layer to Leaflet 1.3.1, the version bundled with the
  // R leaflet package.
  var VectorBaseMap = L.MaplibreGL.extend({
    // Only grid layers register their zoom limits with the map. Without this,
    // the map could be zoomed in without limit.
    beforeAdd: function(map) {
      map._addZoomLimit(this);
    },

    onAdd: function(map) {
      L.MaplibreGL.prototype.onAdd.call(this, map);

      var self = this;
      var glMap = this._glMap;
      var styleLoaded = false;
      var loaded = false;
      glMap.on('style.load', function() { styleLoaded = true; });
      glMap.on('load', function() { loaded = true; });
      glMap.on('error', function(e) {
        console.warn('Basemap error:', e.error && e.error.message);
        // A missing tile, icon or font is tolerable. Failing to load the
        // style or the description of its tile source leaves the map blank.
        var fatal = !styleLoaded || (e.sourceId && !e.tile);
        if (!loaded && fatal && self.options.onFail) {
          var onFail = self.options.onFail;
          self.options.onFail = null;
          // Let MapLibre finish handling the event before removing the layer
          setTimeout(onFail, 0);
        }
      });
    },

    onRemove: function(map) {
      L.MaplibreGL.prototype.onRemove.call(this, map);
      map._removeZoomLimit(this);
    }
  });

  function supportsWebGL() {
    try {
      var canvas = document.createElement('canvas');
      var gl = canvas.getContext('webgl2') || canvas.getContext('webgl');
      if (!gl) return false;
      // Browsers cap the number of live contexts, so release this one
      var ext = gl.getExtension('WEBGL_lose_context');
      if (ext) ext.loseContext();
      return true;
    } catch (e) {
      return false;
    }
  }

  // styleUrl: MapLibre style to display
  // options:  minZoom, maxZoom and attribution of the vector layer
  // fallback: { url, options } of the raster tiles used when the vector
  //           basemap cannot be displayed
  LeafletWidget.methods.addVectorBaseMap = function(
    styleUrl, layerId, group, options, fallback
  ) {
    var layerManager = this.layerManager;

    function addFallback() {
      // Replaces the vector layer, since both share the same layerId
      layerManager.addLayer(
        L.tileLayer(fallback.url, fallback.options), 'tile', layerId, group
      );
    }

    if (!supportsWebGL()) {
      addFallback();
      return;
    }

    layerManager.addLayer(
      new VectorBaseMap({
        style: styleUrl,
        minZoom: options.minZoom,
        maxZoom: options.maxZoom,
        // A fixed attribution, so that Leaflet can remove it again when
        // another basemap is selected
        attributionControl: { customAttribution: options.attribution },
        onFail: addFallback
      }),
      'tile', layerId, group
    );
  };
})();
