import gc
import os
import arcpy

arcpy.env.overwriteOutput = True

# Replace with geodatabase path
work_gdb = r"C:\path\to\your\project.gdb"
raw_footprints = os.path.join(work_gdb, "rawbldgraster_EliminatePolyg")
final_buildings_fc = os.path.join(work_gdb, "buildings_final")

intermediate_fcs = []
intermediate_lyrs = []

# 1. Dissolve to single-part polygons
dissolved_fc = os.path.join(work_gdb, "footprints_singlepart")
intermediate_fcs.append(dissolved_fc)
arcpy.management.Dissolve(
    in_features=raw_footprints,
    out_feature_class=dissolved_fc,
    multi_part="SINGLE_PART",
)

# 2. Circle pass (~2 ft -> 0.61 m)
circles_raw_fc = os.path.join(work_gdb, "buildings_circle_raw")
circles_fc = os.path.join(work_gdb, "buildings_circle_tagged")
intermediate_fcs.extend([circles_raw_fc, circles_fc])

arcpy.ddd.RegularizeBuildingFootprint(
    in_features=dissolved_fc,
    out_feature_class=circles_raw_fc,
    method="CIRCLE",
    tolerance="0.61 Meters",
)
arcpy.management.CopyFeatures(circles_raw_fc, circles_fc)
arcpy.management.AddField(circles_fc, "bldg_type", "TEXT", field_length=16)
arcpy.management.CalculateField(circles_fc, "bldg_type", "'CIRCLE'", "PYTHON3")

# 3. Non-circle size tiers (sq ft -> m^2, ft -> m)
tier_configs = [
    ("SMALL", "Shape_Area < 464.52", "RIGHT_ANGLES", 0.61, 0.61, 0.08, None),
    ("MEDIUM", "Shape_Area >= 464.52 AND Shape_Area <= 2322.58", "RIGHT_ANGLES_AND_DIAGONALS", 0.91, 0.91, 0.08, 1.5),
    ("LARGE", "Shape_Area > 2322.58", "RIGHT_ANGLES_AND_DIAGONALS", 1.22, 1.22, 0.08, 1.5),
]

tier_outputs = []
for name, sql, method, tol, densify, prec, diag_pen in tier_configs:
    lyr_name = f"lyr_{name}"
    intermediate_lyrs.append(lyr_name)
    arcpy.management.MakeFeatureLayer(dissolved_fc, lyr_name, where_clause=sql)
    count = int(arcpy.management.GetCount(lyr_name)[0])
    if count > 0:
        out_tier = os.path.join(work_gdb, f"regularized_{name}")
        intermediate_fcs.append(out_tier)
        kwargs = {
            "in_features": lyr_name,
            "out_feature_class": out_tier,
            "method": method,
            "tolerance": tol,
            "densification": densify,
            "precision": prec,
        }
        if diag_pen is not None:
            kwargs["diagonal_penalty"] = diag_pen
        arcpy.ddd.RegularizeBuildingFootprint(**kwargs)
        arcpy.management.AddField(out_tier, "bldg_type", "TEXT", field_length=16)
        arcpy.management.CalculateField(out_tier, "bldg_type", f"'{name}'", "PYTHON3")
        tier_outputs.append(out_tier)

# 4. Merge tiers, remove small interior holes (~1.86 m^2), and simplify
to_merge = [circles_fc]
if tier_outputs:
    merged_non_circle = os.path.join(work_gdb, "non_circle_merged")
    no_holes_fc = os.path.join(work_gdb, "non_circle_no_holes")
    simp_fc = os.path.join(work_gdb, "non_circle_simp")
    intermediate_fcs.extend([merged_non_circle, no_holes_fc, simp_fc])

    arcpy.management.Merge(tier_outputs, merged_non_circle)
    arcpy.management.EliminatePolygonPart(
        in_features=merged_non_circle,
        out_feature_class=no_holes_fc,
        condition="AREA",
        part_area="1.86 SquareMeters",
        part_option="CONTAINED_ONLY",
    )
    arcpy.cartography.SimplifyBuilding(
        in_features=no_holes_fc,
        out_feature_class=simp_fc,
        simplification_tolerance="1.22 Meters",
    )
    to_merge.append(simp_fc)

# 5. Merge all buildings into one final feature class
arcpy.management.Merge(to_merge, final_buildings_fc)

# 6. Delete intermediate feature layers and feature classes to free memory/disk
for lyr in intermediate_lyrs:
    if arcpy.Exists(lyr):
        arcpy.management.Delete(lyr)

for fc in intermediate_fcs:
    if arcpy.Exists(fc):
        arcpy.management.Delete(fc)

del tier_outputs, to_merge, intermediate_fcs, intermediate_lyrs
gc.collect()

# Verification check
final_count = int(arcpy.management.GetCount(final_buildings_fc)[0])
remaining_temps = [
    p for p in [
        dissolved_fc, circles_raw_fc, circles_fc,
        os.path.join(work_gdb, "regularized_SMALL"),
        os.path.join(work_gdb, "regularized_MEDIUM"),
        os.path.join(work_gdb, "regularized_LARGE"),
        os.path.join(work_gdb, "non_circle_merged"),
        os.path.join(work_gdb, "non_circle_no_holes"),
        os.path.join(work_gdb, "non_circle_simp"),
    ]
    if arcpy.Exists(p)
]
print(f"Final building count in {final_buildings_fc}: {final_count}")
print(f"Remaining intermediate feature classes: {len(remaining_temps)}")
```[cite: 1]

# How to Verify It Worked
1. **Check the final layer count:** Confirm the printed `Final building count` is greater than `0` and open `buildings_final` in ArcGIS Pro to verify that both circular and angled/rectangular buildings appear in one attribute table with `bldg_type` populated[cite: 1].
2. **Check geodatabase cleanup:** Confirm `Remaining intermediate feature classes: 0` is printed and refresh `MyProject.gdb` in the **Catalog** pane to verify temporary layers (`footprints_singlepart`, `regularized_*`, `non_circle_*`) are gone[cite: 1].

<FollowUp label="Want to filter out duplicate buildings that appear in both circles and tiers?" query="How can I avoid duplicate buildings when merging the circle pass with the small, medium, and large regularization tiers in ArcPy?"/>
