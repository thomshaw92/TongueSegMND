# Tongue-QC rating scale

The scales are from Shaw et al. 2025, *Computers in Biology and Medicine*, "Segmentation of the
Human Tongue Musculature Using MRI: Field Guide and Validation in Motor Neuron Disease",
Supplementary Materials, Appendix One, Table One. The anchors below are copied word for word from
that table, so that ratings stay comparable with the published work. Grades run from 1 to 5.

Each scan gets two grades, given independently:

- MRI quality: the image in the tongue region.
- Seg quality: the 4-label tongue segmentation.

Grade the segmentation against the anatomy even when the image is poor; the MRI grade records the
image quality.

## Seg quality (1 to 5)

| | Anchor | Disposition |
|---|---|---|
| **1** | **Unusable Quality.** Either completely unusable segmentations or labels that do not fit the anatomy. | **Fail** |
| **2** | **Poor Quality.** Missing large sections of the required labels or having labels in incorrect locations. Alternatively, this level can also include many (5+) small errors in segmentation. | **Fail** |
| **3** | **Moderate Quality.** More than three errors, but these errors are not so severe as to make the segmentation unusable. The errors could be minor misplacements or inaccuracies in labelling. Despite these errors, the segmentation is generally accurate. | **Pass** |
| **4** | **Good Quality.** The overall quality of the segmentation is good, with either minor errors present or perhaps one large error. However, these errors do not substantially impact the overall utility of the segmentation. | **Pass** |
| **5** | **Excellent Quality.** Virtually error-free. It represents the anatomy accurately without any noticeable mistakes. | **Pass** |

## MRI quality (1 to 5)

| | Anchor | Disposition |
|---|---|---|
| **1** | **Unacceptable Quality.** The tongue is not visible, there are large artifacts obscuring the tongue, extreme motion artifacts are present, or there's a complete lack of contrast or signal. | **Fail** |
| **2** | **Poor Quality.** Smaller artifacts like those described in 1, or minor motion artifacts. However, the tongue is still identifiable despite these issues. | **Fail or check** |
| **3** | **Moderate Quality.** The tongue is shown with adequate quality, but with noticeable imperfections. These may include moderate artifacts, slight motion blur, or some issues with contrast. The overall structure and some of the internal structures of the tongue are discernible, but the image is not ideal for detailed segmentation. | **Pass + check** |
| **4** | **Good Quality.** Minor errors in image quality are present in one or more of the domains (CNR, SNR, ringing, etc.). However, these do not significantly impair the visibility of the tongue structure. | **Pass** |
| **5** | **Excellent Quality.** Perfect image quality across all domains, including CNR, SNR, absence of ringing, and other artefacts. The entire tongue is visible, and the image is ideal for segmentation. | **Pass** |

The ratings file records the disposition of each grade in `mri_disposition` and `seg_disposition`.

## Landmarks (from Appendix Two)

The montage shows six sagittal, six coronal and six axial frames, with the image above and the
overlay below. Hold `h` to hide the overlay, and press `o` to show outlines instead of filled labels.

The label colours are those of the pipeline's QC images. The figures in Appendix Two use other
colours (yellow for superior longitudinal, green for transverse/vertical).

| | Muscle | Colour |
|---|---|---|
| 1 | vertical / transverse | red |
| 2 | superior longitudinal | blue |
| 3 | inferior longitudinal | green |
| 4 | genioglossus | amber |

- Axial: the superior longitudinal is usually W-shaped, and becomes a larger sheet further up,
  because the top of the tongue is superior longitudinal only.
- Coronal: the superior longitudinal and transverse/vertical form an M shape.
- Sagittal: the superior longitudinal is a band across the top quarter of the tongue, starting at
  the front of the palate. Its lower border with transverse/vertical is where the band becomes
  speckled, or where a bright line separates the two. The air in the oral cavity proper, between
  the tongue and the palate, is not labelled.
- The inferior longitudinal lies next to the submandibular and sublingual salivary glands and the
  mylohyoid.
- The mylohyoid forms the floor of the mouth and is not a tongue muscle, so labelling it is an
  error. Styloglossus and palatoglossus are not part of the protocol.

## Tooth artefact (`t`)

Dental and orthodontic metal (fillings, crowns, brackets) causes a signal void with a bright rim,
distortion of the nearby tongue border, and signal loss along the dental arch. It is usually
clearest on axial and coronal frames.

Press `t` to record a tooth artefact. The MRI and Seg grades still describe what you see; the `t`
flag records the cause, so these scans can be excluded later. After the second grade, the app asks
two questions:

1. Volume affected? Yes if the artefact makes the segmentation include or miss tissue.
2. Shape affected? Yes if it distorts the tongue border or its left/right symmetry, even if the
   volume looks right.

The two answers are separate columns, so a scan can be excluded from the volume analysis and kept
for the shape analysis, or the other way round.

## Borderline cases

Grade the worst error you can see, not the average. If you are unsure between two grades, give the
lower one and add a note (`n`).
