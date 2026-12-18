"""Styled QGIS layers for the outputs, written to a .qgz or added to the open project.

Requires an initialised ``QgsApplication``. Call from the main (GUI) thread.
"""

from __future__ import annotations

from pathlib import Path

from qgis.core import (
    Qgis,
    QgsApplication,
    QgsContrastEnhancement,
    QgsCoordinateReferenceSystem,
    QgsFillSymbol,
    QgsLineSymbol,
    QgsMarkerSymbol,
    QgsPalLayerSettings,
    QgsProject,
    QgsRasterBandStats,
    QgsRasterDataProvider,
    QgsTextFormat,
    QgsRasterLayer,
    QgsLayerTreeLayer,
    QgsRuleBasedRenderer,
    QgsSingleBandGrayRenderer,
    QgsSingleBandPseudoColorRenderer,
    QgsStyle,
    QgsVectorLayer,
    QgsVectorLayerSimpleLabeling,
    QgsWkbTypes,
)

OSM_URI = "type=xyz&url=https://tile.openstreetmap.org/{z}/{x}/{y}.png&zmax=19&zmin=0"
# USGS Watershed Boundary Dataset. Layers 1–6 are the 2- through 12-digit units.
# The service draws only the level that fits the current scale, so a single HUC8
# layer is blank at a country-wide view. Covers the United States.
WBD_URI = (
    "crs='EPSG:3857' format='PNG32' layer='1,2,3,4,5,6' "
    "url='https://hydro.nationalmap.gov/arcgis/rest/services/wbd/MapServer'"
)
RAW_GROUP = "Raw data"
BOUNDARY_GROUP = "Model boundary"
MANUAL_DAMS_GROUP = "Manual dams"
RAW_ORDER = (
    # The first entry is the top of the legend, so the outlines draw over the basemap.
    "Watershed outlines",
    "OpenStreetMap",
    "Region of interest",
    "Streams",
    "Stream gauges",
    "Lakes",
    "Lake depth",
    "Dams and control structures",
    "Ground surface",
    "Ground surface hillshade",
    "Ground surface before bathymetry",
    "Bedrock surface",
    "Bedrock surface hillshade",
    "Surficial thickness",
)
REFERENCE_NAMES = frozenset({"OpenStreetMap", "Watershed outlines"})

LAYERS = (
    ("surficial_thickness", "Surficial thickness", "YlOrBr", False),
    ("bedrock_bottom", "Bedrock surface", "Viridis", False),
    ("ground_top", "Ground surface", "Spectral", True),
)
FOCUS_COLOUR = "230,120,0"


def _min_max(path: Path) -> tuple[float, float]:
    layer = QgsRasterLayer(str(path), "stats")
    stats = layer.dataProvider().bandStatistics(1, QgsRasterBandStats.Min | QgsRasterBandStats.Max)
    return stats.minimumValue, stats.maximumValue


def _pseudocolor(layer: QgsRasterLayer, ramp_name: str, invert: bool, value_range: tuple[float, float] | None = None) -> None:
    provider = layer.dataProvider()
    if value_range is None:
        stats = provider.bandStatistics(1, QgsRasterBandStats.Min | QgsRasterBandStats.Max)
        value_range = (stats.minimumValue, stats.maximumValue)
    ramp = QgsStyle.defaultStyle().colorRamp(ramp_name)
    if ramp is None:
        return
    if invert:
        ramp.invert()
    renderer = QgsSingleBandPseudoColorRenderer(provider, 1)
    renderer.setClassificationMin(value_range[0])
    renderer.setClassificationMax(value_range[1])
    renderer.createShader(
        ramp,
        Qgis.ShaderInterpolationMethod.Linear,
        Qgis.ShaderClassificationMethod.Continuous,
        10,
    )
    layer.setRenderer(renderer)


def _smooth(layer: QgsRasterLayer) -> None:
    provider = layer.dataProvider()
    provider.enableProviderResampling(True)
    provider.setZoomedInResamplingMethod(QgsRasterDataProvider.ResamplingMethod.Cubic)
    provider.setZoomedOutResamplingMethod(QgsRasterDataProvider.ResamplingMethod.Bilinear)


def _hillshade(path: Path, name: str) -> QgsRasterLayer:
    """Grey layer from a precomputed GDAL hillshade (QGIS's live hillshade renderer stripes when zoomed in)."""
    layer = QgsRasterLayer(str(path), name)
    _smooth(layer)
    renderer = QgsSingleBandGrayRenderer(layer.dataProvider(), 1)
    enhancement = QgsContrastEnhancement(layer.dataProvider().dataType(1))
    enhancement.setContrastEnhancementAlgorithm(QgsContrastEnhancement.ContrastEnhancementAlgorithm.StretchToMinimumMaximum)
    enhancement.setMinimumValue(0)
    enhancement.setMaximumValue(255)
    renderer.setContrastEnhancement(enhancement)
    layer.setRenderer(renderer)
    layer.setOpacity(0.45)
    return layer


LAKE_RULES = (
    ("Lake bottom ESTIMATED (not measured)", "\"method\" LIKE '%estimated%'", "200,0,160", "dash"),
    ("Lake bottom from measured survey", "\"method\" LIKE '%measured%' AND \"method\" NOT LIKE '%estimated%'", "0,90,220", "solid"),
    ("Lake bottom from local file", "\"method\" = 'local'", "0,150,90", "solid"),
    ("Lake not corrected", "\"method\" = 'skipped'", "120,120,120", "dot"),
)


def _lakes_layer(path: Path, title: str) -> QgsVectorLayer:
    layer = QgsVectorLayer(str(path), title, "ogr")
    if not layer.isValid():
        return layer
    root = QgsRuleBasedRenderer.Rule(None)
    for label, expression, colour, style in LAKE_RULES:
        symbol = QgsFillSymbol.createSimple(
            {"color": "0,0,0,0", "outline_color": colour, "outline_width": "0.6", "outline_style": style}
        )
        root.appendChild(QgsRuleBasedRenderer.Rule(symbol, 0, 0, expression, label))
    layer.setRenderer(QgsRuleBasedRenderer(root))
    return layer


def _add_lake_layers(qproject: QgsProject, group, outputs: dict, lakes_file, water_key: str, ground_range, prefix: str) -> list:
    """Lake outlines (by depth source), lake depth and the uncorrected DEM (hidden) when bathymetry was applied."""
    added = []
    if lakes_file is not None and Path(lakes_file).exists():
        layer = _lakes_layer(Path(lakes_file), f"{prefix}Lakes: bathymetry applied")
        if layer.isValid():
            qproject.addMapLayer(layer, False)
            group.insertLayer(0, layer)
            added.append(layer)
    depth = outputs.get("lake_depth")
    if depth is not None and Path(depth).exists():
        layer = QgsRasterLayer(str(depth), f"{prefix}Lake depth below water surface (m)")
        if layer.isValid():
            _pseudocolor(layer, "Blues", False)
            qproject.addMapLayer(layer, False)
            group.addLayer(layer).setItemVisibilityChecked(False)
            added.append(layer)
    water = outputs.get(water_key)
    if water is not None and Path(water).exists():
        layer = QgsRasterLayer(str(water), f"{prefix}Ground surface before bathymetry (lake water surface) (m)")
        if layer.isValid():
            _smooth(layer)
            _pseudocolor(layer, "Spectral", True, ground_range)
            qproject.addMapLayer(layer, False)
            group.addLayer(layer).setItemVisibilityChecked(False)
            added.append(layer)
    return added


def _remove_group(qproject: QgsProject, title: str) -> None:
    """Remove a layer-tree group and every map layer it contains."""
    root = qproject.layerTreeRoot()
    old = root.findGroup(title)
    if old is None:
        return
    for layer_id in old.findLayerIds():
        qproject.removeMapLayer(layer_id)
    root.removeChildNode(old)


def _path_key(path: Path) -> str:
    return str(Path(path).resolve()).replace("\\", "/").casefold()


def release_paths(qproject: QgsProject, paths) -> None:
    """Remove any map layer whose data source refers to one of ``paths`` (Windows file locks)."""
    keys = {_path_key(p) for p in paths if p is not None}
    if not keys:
        return
    remove = []
    for layer in qproject.mapLayers().values():
        source = layer.source().replace("\\", "/").casefold()
        if any(key in source for key in keys):
            remove.append(layer.id())
    for layer_id in remove:
        qproject.removeMapLayer(layer_id)


def _flush_layer_handles() -> None:
    """Let QGIS finish closing OGR/GDAL handles before a worker overwrites the files."""
    QgsApplication.processEvents()


def release_mesh_layers(qproject: QgsProject, project, spec) -> None:
    """Unload mesh and streams-preview layers so ``write_gpkg`` can replace the GeoPackage."""
    from .mesh import mesh_outputs, streams_preview_path

    _remove_group(qproject, f"{project.name} mesh: {spec.name}")
    _remove_group(qproject, f"{project.name} SWF mesh: {spec.name}")
    preview_title = f"{spec.name} streams (preview)"
    for old in qproject.mapLayersByName(preview_title):
        qproject.removeMapLayer(old.id())
    from .swf_refine import swf_mesh_prefix

    swf_gpkg = swf_mesh_prefix(project, spec).parent / f"{spec.slug}_swf.gpkg"
    release_paths(qproject, (mesh_outputs(project, spec)["gpkg"], streams_preview_path(project, spec), swf_gpkg))
    _flush_layer_handles()


def release_streams_preview(qproject: QgsProject, project, spec) -> None:
    """Unload only the streams preview layer before rewriting the preview GeoPackage."""
    from .mesh import streams_preview_path

    preview_title = f"{spec.name} streams (preview)"
    for old in qproject.mapLayersByName(preview_title):
        qproject.removeMapLayer(old.id())
    release_paths(qproject, (streams_preview_path(project, spec),))
    _flush_layer_handles()


def release_focus_layers(qproject: QgsProject, project, focus) -> None:
    """Unload focus-area layers so DEM / lake outputs can be overwritten."""
    from .focus import focus_outputs

    outputs = focus_outputs(project, focus)
    _remove_group(qproject, f"{project.name} focus: {focus.name}")
    release_paths(
        qproject,
        (
            outputs.get("ground_top"),
            outputs.get("hillshade"),
            outputs.get("water_surface"),
            outputs.get("lake_depth"),
            outputs.get("lakes"),
            Path(focus.boundary_file) if focus.boundary_file else None,
        ),
    )
    _flush_layer_handles()


def _raw_group(qproject: QgsProject):
    root = qproject.layerTreeRoot()
    group = root.findGroup(RAW_GROUP)
    if group is None:
        group = root.insertGroup(0, RAW_GROUP)
    return group


def _drop_named(qproject: QgsProject, name: str) -> None:
    group = qproject.layerTreeRoot().findGroup(RAW_GROUP)
    if group is None:
        return
    for child in list(group.children()):
        layer = child.layer()
        if layer is not None and layer.name() == name:
            qproject.removeMapLayer(layer.id())


def _raw_index(group, name: str) -> int:
    """Index that keeps ``name`` in RAW_ORDER among the layers already in the group."""
    rank = {title: index for index, title in enumerate(RAW_ORDER)}
    target = rank.get(name, len(RAW_ORDER))
    index = 0
    for child in group.children():
        layer = child.layer()
        child_name = layer.name() if layer is not None else ""
        if rank.get(child_name, len(RAW_ORDER)) <= target:
            index += 1
    return index


def _add_raw(qproject: QgsProject, layer, visible: bool = True):
    if not layer.isValid():
        return None
    _drop_named(qproject, layer.name())
    group = _raw_group(qproject)
    # addMapLayer(..., False) keeps the layer out of the legend. A new tree node is
    # inserted at the ordered index. Removing a node and adding it again deletes the
    # layer, because the open project drops registry layers that leave the tree.
    qproject.addMapLayer(layer, False)
    node = QgsLayerTreeLayer(layer)
    group.insertChildNode(_raw_index(group, layer.name()), node)
    node.setItemVisibilityChecked(visible)
    group.setExpanded(True)
    return layer


def add_reference_layer(qproject: QgsProject, kind: str):
    """OpenStreetMap, or US watershed outlines, as the first child of the Raw data group."""
    if kind == "watershed":
        layer = QgsRasterLayer(WBD_URI, "Watershed outlines", "arcgismapserver")
    else:
        layer = QgsRasterLayer(OSM_URI, "OpenStreetMap", "wms")
    return _add_raw(qproject, layer, True)


def release_surfaces_layers(qproject: QgsProject, project) -> None:
    """Unload downloaded layers so a new gather can rewrite the files. The reference map stays."""
    _remove_group(qproject, f"{project.name} surfaces")
    _remove_group(qproject, f"{project.name} project area")
    _remove_group(qproject, f"{project.name} dams and control structures")
    _remove_group(qproject, BOUNDARY_GROUP)
    group = qproject.layerTreeRoot().findGroup(RAW_GROUP)
    if group is not None:
        for child in list(group.children()):
            layer = child.layer()
            if layer is not None and layer.name() not in REFERENCE_NAMES:
                qproject.removeMapLayer(layer.id())
    paths = [project.surfaces_dir]
    if project.boundary_file:
        paths.append(Path(project.boundary_file))
    from .dams import inventory_geojson
    from .streams import raw_streams_path

    paths.append(inventory_geojson(project))
    paths.append(raw_streams_path(project))
    release_paths(qproject, paths)
    _flush_layer_handles()


def _add_model_boundary(qproject: QgsProject, project) -> list:
    if not project.has_boundary or not project.boundary_file:
        return []
    path = Path(project.boundary_file)
    if not path.is_file():
        return []
    _remove_group(qproject, BOUNDARY_GROUP)
    layer = _outline(path, "Model boundary", "26,150,65", "0.8")
    if not layer.isValid():
        return []
    # The file is EPSG:4326 GeoJSON. Without a CRS, QGIS treats the degrees as
    # project metres and the outline is drawn far from the map.
    if layer.crs().authid() != "EPSG:4326":
        layer.setCrs(QgsCoordinateReferenceSystem("EPSG:4326"))
    group = qproject.layerTreeRoot().insertGroup(0, BOUNDARY_GROUP)
    qproject.addMapLayer(layer, False)
    group.addLayer(layer)
    return [layer]


def release_model_boundary(qproject: QgsProject) -> None:
    """Drop the Model boundary group so the GeoJSON can be rewritten."""
    _remove_group(qproject, BOUNDARY_GROUP)
    _flush_layer_handles()


def show_model_boundary(qproject: QgsProject, project) -> list:
    """Show the saved outline as its own Model boundary group, above Raw data."""
    return _add_model_boundary(qproject, project)


def show_raw_streams(qproject: QgsProject, project) -> list:
    """Replace the Streams layer under Raw data."""
    return _add_streams_layer(qproject, project)


def show_control_structures(qproject: QgsProject, project) -> list:
    """Replace the Dams and control structures layer under Raw data."""
    return _add_dam_layer(qproject, project)


def release_download_files(qproject: QgsProject, project, component: str) -> None:
    """Unload the files this download will rewrite. A single piece leaves the other layers in place."""
    if component in ("everything", "surfaces"):
        release_surfaces_layers(qproject, project)
        return
    paths = []
    if component == "gauges":
        from .flows import area_gauges_path

        paths.append(area_gauges_path(project))
    elif component == "streams":
        from .streams import raw_streams_path

        paths.append(raw_streams_path(project))
    elif component == "streams_gauges":
        from .flows import area_gauges_path
        from .streams import raw_streams_path

        paths.append(area_gauges_path(project))
        paths.append(raw_streams_path(project))
    elif component == "lakes":
        paths.append(project.surfaces_dir / "ground_top.tif")
        paths.append(project.surfaces_dir / "lakes.geojson")
        paths.append(project.surfaces_dir / "lake_depth.tif")
    elif component == "dams":
        from .dams import inventory_geojson

        paths.append(inventory_geojson(project))
    if paths:
        release_paths(qproject, paths)
        _flush_layer_handles()


def _add_streams_layer(qproject: QgsProject, project) -> list:
    from .streams import raw_streams_path

    path = raw_streams_path(project)
    if not path.is_file():
        return []
    layer = QgsVectorLayer(str(path), "Streams", "ogr")
    if not layer.isValid():
        return []
    layer.renderer().setSymbol(QgsLineSymbol.createSimple({"color": "0,90,180", "width": "0.6", "capstyle": "round"}))
    added = _add_raw(qproject, layer, True)
    return [added] if added is not None else []


def _add_dam_layer(qproject: QgsProject, project) -> list:
    from .dams import inventory_geojson

    path = inventory_geojson(project)
    if not path.is_file():
        return []
    layer = QgsVectorLayer(str(path), "Dams and control structures", "ogr")
    if not layer.isValid():
        return []
    rules = QgsRuleBasedRenderer.Rule(None)
    known = QgsMarkerSymbol.createSimple({"name": "circle", "color": "20,70,140", "size": "3", "outline_style": "no"})
    rules.appendChild(QgsRuleBasedRenderer.Rule(known, 0, 0, '"control_m" IS NOT NULL', "Control stage known"))
    location = QgsMarkerSymbol.createSimple({"name": "circle", "color": "200,90,20", "size": "2.4", "outline_style": "no"})
    rules.appendChild(QgsRuleBasedRenderer.Rule(location, 0, 0, '"control_m" IS NULL', "Location only"))
    layer.setRenderer(QgsRuleBasedRenderer(rules))
    added = _add_raw(qproject, layer, True)
    return [added] if added is not None else []


def show_manual_dams(qproject: QgsProject, project) -> list:
    """Show digitized crest / spill / return under a Manual dams group."""
    from qgis.core import QgsFeature, QgsGeometry, QgsPointXY

    from .manual_dams import load_manual_dams

    _remove_group(qproject, MANUAL_DAMS_GROUP)
    dams = load_manual_dams(project)
    if not dams:
        return []
    crs = f"EPSG:{project.epsg}" if project.epsg else "EPSG:4326"
    crests = QgsVectorLayer(f"LineString?crs={crs}&field=name:string&field=role:string", "Dam crests", "memory")
    points = QgsVectorLayer(f"Point?crs={crs}&field=name:string&field=role:string", "Spill and return", "memory")
    crest_feats = []
    point_feats = []
    for dam in dams:
        if len(dam.crest_xy) >= 2:
            feat = QgsFeature(crests.fields())
            feat.setAttributes([dam.name, "crest"])
            feat.setGeometry(QgsGeometry.fromPolylineXY([QgsPointXY(x, y) for x, y in dam.crest_xy]))
            crest_feats.append(feat)
        if dam.spill_xy is not None:
            feat = QgsFeature(points.fields())
            feat.setAttributes([dam.name, "spill"])
            feat.setGeometry(QgsGeometry.fromPointXY(QgsPointXY(dam.spill_xy[0], dam.spill_xy[1])))
            point_feats.append(feat)
        if dam.return_xy is not None:
            feat = QgsFeature(points.fields())
            feat.setAttributes([dam.name, "return"])
            feat.setGeometry(QgsGeometry.fromPointXY(QgsPointXY(dam.return_xy[0], dam.return_xy[1])))
            point_feats.append(feat)
    if crest_feats:
        crests.dataProvider().addFeatures(crest_feats)
        crests.renderer().setSymbol(
            QgsLineSymbol.createSimple({"color": "180,40,40", "width": "1.2", "capstyle": "round"})
        )
    if point_feats:
        points.dataProvider().addFeatures(point_feats)
        rules = QgsRuleBasedRenderer.Rule(None)
        spill = QgsMarkerSymbol.createSimple(
            {"name": "triangle", "color": "20,120,60", "size": "3.2", "outline_style": "no"}
        )
        rules.appendChild(QgsRuleBasedRenderer.Rule(spill, 0, 0, "\"role\" = 'spill'", "Spill"))
        ret = QgsMarkerSymbol.createSimple(
            {"name": "square", "color": "20,70,140", "size": "2.8", "outline_style": "no"}
        )
        rules.appendChild(QgsRuleBasedRenderer.Rule(ret, 0, 0, "\"role\" = 'return'", "Return"))
        points.setRenderer(QgsRuleBasedRenderer(rules))
    group = qproject.layerTreeRoot().insertGroup(0, MANUAL_DAMS_GROUP)
    added = []
    for layer in (crests, points):
        if layer.featureCount() <= 0:
            continue
        qproject.addMapLayer(layer, False)
        group.addLayer(layer)
        added.append(layer)
    if not added:
        _remove_group(qproject, MANUAL_DAMS_GROUP)
    return added


def populate(qproject: QgsProject, project, result, add_basemap: bool = True) -> list:
    """Add downloaded layers under the Raw data group. The model boundary stays in its own group."""
    release_surfaces_layers(qproject, project)
    added = _add_model_boundary(qproject, project)

    for i, vec in enumerate(result.boundary_files):
        if i == 0 and project.has_boundary:
            continue
        layer = QgsVectorLayer(str(vec), Path(vec).stem, "ogr")
        if layer.isValid() and layer.geometryType() == Qgis.GeometryType.Polygon:
            symbol = QgsFillSymbol.createSimple({"color": "0,0,0,0", "outline_color": "90,90,90", "outline_width": "0.6"})
            layer.renderer().setSymbol(symbol)
        placed = _add_raw(qproject, layer, True)
        if placed is not None:
            added.append(placed)

    ground_range = _min_max(result.outputs["ground_top"]) if "ground_top" in result.outputs else None

    for key, title, ramp, invert in LAYERS:
        path = result.outputs.get(key)
        if path is None:
            continue
        shade_path = result.hillshades.get(key)
        if shade_path is not None:
            shade = _hillshade(shade_path, f"{title} hillshade")
            placed = _add_raw(qproject, shade, False)
            if placed is not None:
                added.append(placed)
        layer = QgsRasterLayer(str(path), title)
        if not layer.isValid():
            continue
        _smooth(layer)
        _pseudocolor(layer, ramp, invert, ground_range if key == "ground_top" else None)
        placed = _add_raw(qproject, layer, key == "ground_top")
        if placed is not None:
            added.append(placed)
    water = result.outputs.get("ground_top_water_surface")
    if water is not None and Path(water).exists():
        layer = QgsRasterLayer(str(water), "Ground surface before bathymetry")
        if layer.isValid():
            _smooth(layer)
            _pseudocolor(layer, "Spectral", True, ground_range)
            placed = _add_raw(qproject, layer, False)
            if placed is not None:
                added.append(placed)
    if result.lakes_file is not None and Path(result.lakes_file).exists():
        layer = _lakes_layer(Path(result.lakes_file), "Lakes")
        placed = _add_raw(qproject, layer, True)
        if placed is not None:
            added.append(placed)
    depth = result.outputs.get("lake_depth")
    if depth is not None and Path(depth).exists():
        layer = QgsRasterLayer(str(depth), "Lake depth")
        if layer.isValid():
            _pseudocolor(layer, "Blues", False)
            placed = _add_raw(qproject, layer, False)
            if placed is not None:
                added.append(placed)
    added += _add_streams_layer(qproject, project)
    added += _add_dam_layer(qproject, project)
    added += add_rough_area_layers(qproject, project)

    if add_basemap and not any(
        isinstance(layer, QgsRasterLayer) and layer.name() == "OpenStreetMap" for layer in qproject.mapLayers().values()
    ):
        placed = add_reference_layer(qproject, "osm")
        if placed is not None:
            added.append(placed)
    return added


def add_rough_area_layers(qproject: QgsProject, project) -> list:
    """Show the region of interest and the gauging stations saved inside it, under Raw data."""
    from .flows import area_gauges_path

    _remove_group(qproject, f"{project.name} project area")
    added = []
    rough = Path(project.rough_area_file) if project.rough_area_file else None
    if rough is not None and rough.is_file():
        layer = _outline(rough, "Region of interest", "30,90,200", "0.7")
        placed = _add_raw(qproject, layer, True)
        if placed is not None:
            added.append(placed)
    gauges = area_gauges_path(project)
    if gauges.is_file():
        layer = QgsVectorLayer(str(gauges), "Stream gauges", "ogr")
        # An empty FeatureCollection has no geometry, so QGIS opens a valid layer
        # whose renderer is None. setSymbol then raises and the download never starts.
        if (
            layer.isValid()
            and layer.geometryType() == QgsWkbTypes.PointGeometry
            and layer.renderer() is not None
        ):
            symbol = QgsMarkerSymbol.createSimple(
                {"name": "circle", "color": "20,70,140", "size": "2.6", "outline_color": "255,255,255", "outline_width": "0.2"}
            )
            layer.renderer().setSymbol(symbol)
            label = QgsPalLayerSettings()
            label.enabled = True
            label.isExpression = True
            label.fieldName = (
                "concat(\"station_name\", ' (', \"agency\", ')', "
                "if(\"mean_m3s\" is null, '', concat(' ', format_number(\"mean_m3s\", 2), ' m3/s')))"
            )
            text = QgsTextFormat()
            text.setSize(8)
            label.setFormat(text)
            layer.setLabeling(QgsVectorLayerSimpleLabeling(label))
            layer.setLabelsEnabled(True)
            placed = _add_raw(qproject, layer, True)
            if placed is not None:
                added.append(placed)
    return added


def _outline(path: Path, title: str, colour: str, width: str = "0.8") -> QgsVectorLayer:
    layer = QgsVectorLayer(str(path), title, "ogr")
    if layer.isValid():
        symbol = QgsFillSymbol.createSimple({"color": "0,0,0,0", "outline_color": colour, "outline_width": width})
        layer.renderer().setSymbol(symbol)
    return layer


def populate_focus(qproject: QgsProject, project, focus) -> list:
    """Add a built focus area (outline, ground surface, hillshade) as a "<name> focus: <focus>" group."""
    from .focus import focus_outputs

    outputs = focus_outputs(project, focus)
    title = f"{project.name} focus: {focus.name}"
    release_focus_layers(qproject, project, focus)
    root = qproject.layerTreeRoot()
    group = root.insertGroup(0, title)
    added = []
    outline = _outline(Path(focus.boundary_file), f"{focus.name} outline", FOCUS_COLOUR, "1.0")
    if outline.isValid():
        qproject.addMapLayer(outline, False)
        group.addLayer(outline)
        added.append(outline)
    regional = project.surfaces_dir / "ground_top.tif"
    ground_range = _min_max(regional) if regional.exists() else None
    shade_path = outputs.get("hillshade")
    if shade_path is not None and shade_path.exists():
        shade = _hillshade(shade_path, f"{focus.name} hillshade")
        if shade.isValid():
            qproject.addMapLayer(shade, False)
            group.addLayer(shade)
            added.append(shade)
    dem_path = outputs.get("ground_top")
    if dem_path is not None and dem_path.exists():
        lakes = " with lake bottoms (bathymetry)" if outputs["water_surface"].exists() else ""
        layer = QgsRasterLayer(str(dem_path), f"{focus.name} ground surface{lakes} {focus.resolution_m:g} m")
        if layer.isValid():
            _smooth(layer)
            _pseudocolor(layer, "Spectral", True, ground_range)
            qproject.addMapLayer(layer, False)
            group.addLayer(layer)
            added.append(layer)
    lake_outputs = {"lake_depth": outputs["lake_depth"], "water_surface": outputs["water_surface"]}
    added += _add_lake_layers(
        qproject, group, lake_outputs, outputs["lakes"], "water_surface", ground_range, f"{focus.name}: "
    )
    return added


MESH_COLOUR = "30,60,200"
NODE_RULES = (
    ("Fixed node (boundary, user point)", '"fixed" = 1', "220,30,30", "1.6"),
    ("Free node (may move when smoothed)", '"fixed" = 0', "30,60,200", "1.0"),
)
STREAM_NODE_RULES = (
    ("Stream node on boundary (fixed)", '"stream_level" > 0 AND "fixed" = 1', "0,170,220", "1.8"),
    ("Stream node (may move when smoothed)", '"stream_level" > 0 AND "fixed" = 0', "0,140,180", "1.4"),
    ("Fixed node (boundary, user point)", '"fixed" = 1 AND "stream_level" = 0', "220,30,30", "1.6"),
    ("Free node (may move when smoothed)", '"fixed" = 0', "30,60,200", "1.0"),
)
STREAM_STYLES = ((1, "0,40,140", "1.0"), (2, "20,90,220", "0.7"), (3, "0,160,230", "0.5"))


def streams_layer(path: Path, title: str, layer_name: str = "streams") -> QgsVectorLayer:
    """Ranked streams styled by level (darker and wider for the main river)."""
    layer = QgsVectorLayer(f"{path}|layername={layer_name}", title, "ogr")
    if not layer.isValid():
        return layer
    root = QgsRuleBasedRenderer.Rule(None)
    for level, colour, width in STREAM_STYLES:
        symbol = QgsLineSymbol.createSimple({"color": colour, "width": width, "capstyle": "round"})
        root.appendChild(QgsRuleBasedRenderer.Rule(symbol, 0, 0, f'"level" = {level}', f"Level {level}"))
    symbol = QgsLineSymbol.createSimple({"color": "90,190,240", "width": "0.35"})
    root.appendChild(QgsRuleBasedRenderer.Rule(symbol, 0, 0, '"level" > 3', "Level 4 and above"))
    layer.setRenderer(QgsRuleBasedRenderer(root))
    return layer


def populate_mesh(qproject: QgsProject, project, spec) -> list:
    """Add a built mesh (elements, fixed/free nodes) as a "<name> mesh: <mesh>" group."""
    from .mesh import mesh_outputs

    gpkg = mesh_outputs(project, spec)["gpkg"]
    title = f"{project.name} mesh: {spec.name}"
    release_mesh_layers(qproject, project, spec)
    if not gpkg.exists():
        return []
    root = qproject.layerTreeRoot()
    group = root.insertGroup(0, title)
    added = []
    nodes = QgsVectorLayer(f"{gpkg}|layername=nodes", f"{spec.name} nodes", "ogr")
    if nodes.isValid():
        rules = QgsRuleBasedRenderer.Rule(None)
        has_streams = nodes.fields().indexOf("stream_level") >= 0
        for label, expression, colour, size in STREAM_NODE_RULES if has_streams else NODE_RULES:
            symbol = QgsMarkerSymbol.createSimple({"name": "circle", "color": colour, "size": size, "outline_style": "no"})
            rules.appendChild(QgsRuleBasedRenderer.Rule(symbol, 0, 0, expression, label))
        nodes.setRenderer(QgsRuleBasedRenderer(rules))
        qproject.addMapLayer(nodes, False)
        group.addLayer(nodes)
        added.append(nodes)
    streams = streams_layer(gpkg, f"{spec.name} streams")
    if streams.isValid():
        qproject.addMapLayer(streams, False)
        group.addLayer(streams)
        added.append(streams)
    elements = _outline(Path(f"{gpkg}|layername=elements"), f"{spec.name} triangles", MESH_COLOUR, "0.2")
    if elements.isValid():
        qproject.addMapLayer(elements, False)
        group.addLayer(elements)
        added.append(elements)
    from .swf_refine import swf_mesh_prefix

    swf_gpkg = swf_mesh_prefix(project, spec).parent / f"{spec.slug}_swf.gpkg"
    if swf_gpkg.is_file():
        swf_group = root.insertGroup(0, f"{project.name} SWF mesh: {spec.name}")
        swf_elements = _outline(
            Path(f"{swf_gpkg}|layername=elements"), f"{spec.name} SWF triangles", "0,110,130", "0.15"
        )
        if swf_elements.isValid():
            qproject.addMapLayer(swf_elements, False)
            swf_group.addLayer(swf_elements)
            added.append(swf_elements)
    return added


def dams_group_title(project) -> str:
    return f"{project.name} dams and control structures"


def release_dam_layers(qproject: QgsProject, project) -> None:
    """Unload the control-structure layer so the GeoJSON can be rewritten."""
    from .dams import inventory_geojson

    _remove_group(qproject, dams_group_title(project))
    _drop_named(qproject, "Dams and control structures")
    release_paths(qproject, (inventory_geojson(project),))
    _flush_layer_handles()


def populate_dams(qproject: QgsProject, project) -> list:
    """Add control structures under Raw data: blue where a control stage is known, orange for location only."""
    release_dam_layers(qproject, project)
    return _add_dam_layer(qproject, project)


def write_qgz(project, result=None) -> Path:
    """Write ``<output>/<slug>.qgz`` with the styled regional outputs, every built focus area and mesh."""
    if result is None and (project.surfaces_dir / "sources.json").exists():
        from .pipeline import load_result

        result = load_result(project)
    qproject = QgsProject()
    qproject.setCrs(QgsCoordinateReferenceSystem(f"EPSG:{project.epsg}"))
    qproject.setTitle(f"{project.name} surfaces")
    if result is not None:
        populate(qproject, project, result)
    for focus in project.focus_areas:
        if focus.status == "built":
            populate_focus(qproject, project, focus)
    for spec in project.meshes:
        if spec.status == "built":
            populate_mesh(qproject, project, spec)
    populate_dams(qproject, project)
    path = project.qgz_path
    if not qproject.write(str(path)):
        raise RuntimeError(f"Could not write {path}: {qproject.error()}")
    return path


def refresh_qgz(project, result=None) -> str:
    """Rewrite the project's .qgz unless it is the project open in QGIS (whose layers the caller has already
    updated); rewriting the open file makes QGIS warn that it changed on disk."""
    open_file = QgsProject.instance().fileName()
    if open_file and Path(open_file).resolve() == project.qgz_path.resolve():
        return f"Layers added to the open QGIS project; save it (Ctrl+S) to keep them in {project.qgz_path.name}"
    return f"QGIS project written: {write_qgz(project, result)}"


def _set_home_path(qproject: QgsProject, home: str) -> None:
    """Set project home path across QGIS API variants without raising AttributeError.

    Older/newer builds expose ``setHomePath`` or ``setPresetHomePath`` (the latter
    backs the ``presetHomePath`` property). If neither setter exists, skip safely.
    """
    for name in ("setHomePath", "setPresetHomePath"):
        setter = getattr(qproject, name, None)
        if callable(setter):
            setter(home)
            return


def bind_open_qgz(project) -> None:
    """Point the open QGIS project at ``project.qgz_path`` so Save/Save As use the model folder."""
    qproject = QgsProject.instance()
    path = str(project.qgz_path.resolve())
    if Path(qproject.fileName() or "").resolve() != project.qgz_path.resolve():
        qproject.setFileName(path)
    _set_home_path(qproject, str(project.output_path.resolve()))
    if not qproject.title():
        qproject.setTitle(project.name)
