@echo off
call C:\Users\youruser\miniforge3\Scripts\activate.bat pdal

if not exist minneapolis_NW.laz pdal pipeline pipeline.json --readers.ept.bounds="([-10390000, -10382000], [5617000, 5630000])" --writers.las.filename=minneapolis_NW.laz --stream
if not exist minneapolis_NE.laz pdal pipeline pipeline.json --readers.ept.bounds="([-10382000, -10374000], [5617000, 5630000])" --writers.las.filename=minneapolis_NE.laz --stream
if not exist minneapolis_SW.laz pdal pipeline pipeline.json --readers.ept.bounds="([-10390000, -10382000], [5604000, 5617000])" --writers.las.filename=minneapolis_SW.laz --stream
if not exist minneapolis_SE.laz pdal pipeline pipeline.json --readers.ept.bounds="([-10382000, -10374000], [5604000, 5617000])" --writers.las.filename=minneapolis_SE.laz --stream

echo Done
pause
