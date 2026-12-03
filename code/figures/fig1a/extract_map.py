"""Extract the geographical paths of the Ministry's GS(2020)4403 EPS to SVG.

The source file has no machine-readable country names. Feature numbers refer
to its paint order in the checked Ghostscript / MuPDF conversion. No vertices
are inferred from a gazetteer or imported from another map.
"""
import argparse
import hashlib
import json
import re
import subprocess
import tempfile
import zipfile
from pathlib import Path
from xml.etree import ElementTree as ET

import fitz

ARCHIVE_SHA256 = "1a2fd49675820548f30da6b2da123e6122ccae345d2190db4ed16d43d6ac5431"
SVG = "http://www.w3.org/2000/svg"
ET.register_namespace("", SVG)


def coordinate(point):
    return f"{point.x:.3f} {point.y:.3f}"


def path_data(drawing):
    """Retain native cubic curves, subpaths and closing segments."""
    commands = []
    previous = None
    for item in drawing["items"]:
        kind, *points = item
        if kind == "re":
            rect, direction = points
            corners = [rect.tl, rect.tr, rect.br, rect.bl]
            if direction == 1:
                corners.reverse()
            commands.extend(["M" + coordinate(corners[0]),
                             *["L" + coordinate(x) for x in corners[1:]], "Z"])
            previous = None
            continue
        if kind not in ("c", "l"):
            raise ValueError(f"Unexpected path operator: {kind}")
        if previous != points[0]:
            commands.append("M" + coordinate(points[0]))
        commands.append(("C" if kind == "c" else "L") +
                        " ".join(coordinate(p) for p in points[1:]))
        previous = points[-1]
    if drawing["closePath"]:
        commands.append("Z")
    return "".join(commands)


def extract(archive, output):
    if hashlib.sha256(archive.read_bytes()).hexdigest() != ARCHIVE_SHA256:
        raise ValueError("Unexpected base map. Reconcile the country crosswalk before using another edition.")
    with tempfile.TemporaryDirectory() as temp:
        folder = Path(temp)
        with zipfile.ZipFile(archive) as zipped:
            (member,) = [n for n in zipped.namelist() if n.lower().endswith(".eps")]
            (folder / "source.eps").write_bytes(zipped.read(member))
        subprocess.run(["gs", "-q", "-dSAFER", "-dBATCH", "-dNOPAUSE", "-dEPSCrop",
                        "-sDEVICE=pdfwrite", "-sOutputFile=source.pdf", "source.eps"],
                       cwd=folder, check=True)
        with fitz.open(folder / "source.pdf") as doc:
            drawings = doc[0].get_drawings()

    # A fingerprint ties the crosswalk to the actual paths, including their order.
    chosen = [*range(1014), *range(1507, 3154)]
    commands = {i: path_data(drawings[i]) for i in chosen}
    digest = hashlib.sha256(json.dumps(commands, separators=(",", ":")).encode()).hexdigest()
    if digest != "2f518562d6e766f697f385c02c990b2c6213caad0bf6ed71890fe419e0459dc1":
        raise ValueError(f"Cartographic paths differ from the checked edition: {digest}")

    root = ET.Element(f"{{{SVG}}}svg", {"viewBox": "-2 47 1644 1035"})
    for i, data in commands.items():
        draw = drawings[i]
        att = {"id": f"feature-{i}", "d": data, "fill": "none", "stroke": "none"}
        if i <= 1013 or 3097 <= i <= 3102:
            att["class"] = "land"
            if i in (0, 380):
                att["class"] = "water"
            elif i == 582 or (211 <= i <= 291 and draw["fill"] == (1., 1., 1.)):
                att["class"] = "source-white"
        elif 1507 <= i <= 1570:
            att["class"] = "lake"
        elif i in (1571, 1572):
            att["class"] = "ice"
        elif 3103 <= i <= 3116 or 3151 <= i <= 3153:
            att["class"] = "boundary"
        elif 3091 <= i <= 3096:
            att["class"] = "water"
        else:
            att["class"] = "islet" if draw["type"] in ("f", "fs") else "coast"
        if draw["fill"]:
            att["fill-rule"] = "evenodd" if draw["even_odd"] else "nonzero"
        if draw["color"]:
            att["stroke-width"] = f'{draw["width"]:.3f}'
            att["stroke-linecap"] = ["butt","round","square"][max(draw["lineCap"])]
            att["stroke-linejoin"] = ["miter","round","bevel"][int(draw["lineJoin"])]
            dash = re.fullmatch(r"\[\s*([^\]]*?)\s*\]\s*(\S+)", draw["dashes"])
            if dash and dash[1]:
                att["stroke-dasharray"], att["stroke-dashoffset"] = dash[1], dash[2]
        ET.SubElement(root, f"{{{SVG}}}path", att)
    ET.ElementTree(root).write(output, encoding="utf-8", xml_declaration=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archive", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    extract(args.archive, args.output)
