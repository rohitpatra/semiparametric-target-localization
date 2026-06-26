# CAVIAR "Walk1" data

The real-data example in the chapter analyzes the **Walk1** sequence from the
**CAVIAR** project (Context Aware Vision using Image-based Active Recognition),
EC Funded project **IST-2001-37540**. The footage is from a wide-angle CCTV
camera in the entrance lobby of INRIA Labs, Grenoble, France.

Project home: http://homepages.inf.ed.ac.uk/rbf/CAVIAR/

## Why the frames are bundled here

The frames were originally distributed at

```
http://groups.inf.ed.ac.uk/vision/CAVIAR/CAVIARDATA1/Walk1/Walk1_jpg.tar.gz
```

**That URL is no longer reachable.** To keep the analysis fully reproducible,
the frames this chapter uses are included directly in this folder:

```
Walk1/
  Walk1020.jpg … Walk1610.jpg   the walking sequence (frame 1380 is analyzed)
  background/
    Walk1000.jpg … Walk1230.jpg empty-lobby frames; frames 1002–1019 and
                                1182–1230 are averaged into the background b(X)
```

Each frame is `384 × 288 × 3` (RGB). The analyzed frame is `Walk1380.jpg`.

## Attribution / terms

These images are © the CAVIAR project and are redistributed here solely for
research reproducibility. If you use the data, please credit the CAVIAR project
(EC project IST-2001-37540) and consult the project page above for terms.
