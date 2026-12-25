function cleanLoop(points) {
  const clean = [];
  for (const p of points) {
    if (
      !clean.length ||
      Math.hypot(
        p[0] - clean[clean.length - 1][0],
        p[1] - clean[clean.length - 1][1],
      ) > 1e-6
    ) {
      clean.push(p);
    }
  }
  if (
    clean.length > 1 &&
    Math.hypot(
      clean[0][0] - clean[clean.length - 1][0],
      clean[0][1] - clean[clean.length - 1][1],
    ) < 1e-6
  ) {
    clean.pop();
  }
  return clean;
}

function signedArea(pts) {
  let s = 0;
  for (let i = 0; i < pts.length; i++) {
    const a = pts[i],
      b = pts[(i + 1) % pts.length];
    s += a[0] * b[1] - b[0] * a[1];
  }
  return s / 2;
}

function makeWire2D(oc, points, z) {
  const clean = cleanLoop(points);
  const mk = new oc.BRepBuilderAPI_MakeWire();
  for (let i = 0; i < clean.length; i++) {
    const a = clean[i],
      b = clean[(i + 1) % clean.length];
    const edge = new oc.BRepBuilderAPI_MakeEdge(
      new oc.gp_Pnt(a[0], a[1], z),
      new oc.gp_Pnt(b[0], b[1], z),
    );
    mk.Add(edge.Edge());
  }
  return mk.Wire();
}

// Each long edge is one interpolated, C2-continuous OCC curve. Join the
// ends across the thickness, not once per turn or at the bridle.
function makeRibbon(oc, spec) {
  const wire = new oc.BRepBuilderAPI_MakeWire();
  const point = ([x, y]) => new oc.gp_Pnt(x, y, spec.zMin);
  const spline = (points) => {
    const array = new oc.NCollection_Array1_gp_Pnt(1, points.length);
    points.forEach((p, i) => array.SetValue(i + 1, point(p)));
    const curve = new oc.GeomAPI_Interpolate(
      new oc.NCollection_HArray1_gp_Pnt(array),
      false,
      1e-7,
    );
    curve.Perform();
    if (!curve.IsDone())
      throw new Error("Unable to interpolate mainspring edge");
    const edge = curve.Curve();
    // Bounded spans keep the mesher's curvature estimates local without
    // interrupting continuity: every span belongs to the same spline.
    const start = edge.FirstParameter(),
      end = edge.LastParameter();
    const spans = Math.ceil(points.length / 6);
    for (let i = 0; i < spans; i++) {
      wire.Add(
        new oc.BRepBuilderAPI_MakeEdge(
          edge,
          start + ((end - start) * i) / spans,
          start + ((end - start) * (i + 1)) / spans,
        ).Edge(),
      );
    }
  };
  const end = (a, b) =>
    wire.Add(new oc.BRepBuilderAPI_MakeEdge(point(a), point(b)).Edge());
  spline(spec.outer);
  end(spec.outer.at(-1), spec.inner.at(-1));
  spline([...spec.inner].reverse());
  end(spec.inner[0], spec.outer[0]);
  const face = new oc.BRepBuilderAPI_MakeFace(wire.Wire(), true).Face();
  return new oc.BRepPrimAPI_MakePrism(
    face,
    new oc.gp_Vec(0, 0, spec.height),
    false,
    true,
  ).Shape();
}

function makeProfile(oc, spec) {
  const point = ([x, y]) => new oc.gp_Pnt(x, y, spec.zMin);
  function path(segments, hole, z = spec.zMin) {
    const wire = new oc.BRepBuilderAPI_MakeWire();
    segments.forEach((segment, i) => {
      const poles = [...segment, segments[(i + 1) % segments.length][0]].map(
        ([x, y]) => new oc.gp_Pnt(x, y, z),
      );
      if (poles.length === 2) {
        wire.Add(new oc.BRepBuilderAPI_MakeEdge(...poles).Edge());
      } else {
        const array = new oc.NCollection_Array1_gp_Pnt(1, poles.length);
        poles.forEach((p, j) => array.SetValue(j + 1, p));
        wire.Add(
          new oc.BRepBuilderAPI_MakeEdge(new oc.Geom_BezierCurve(array)).Edge(),
        );
      }
    });
    const result = wire.Wire();
    if (signedArea(segments.map((s) => s[0])) < 0 !== hole) result.Reverse();
    return result;
  }
  if (spec.op === "anglage" || spec.op === "aperture") {
    const entrance = spec.op === "aperture";
    // Parallel control polygons preserve the number and order of the ruled faces.
    const { outline, zMin, height, bevel } = spec;
    const poles = outline.flat();
    const sign = Math.sign(signedArea(poles));
    const normal = ([x, y], [u, v]) => {
      const scale = sign / Math.hypot(u - x, v - y);
      return [(y - v) * scale, (u - x) * scale];
    };
    let i = 0;
    const offset = outline.map((segment) =>
      segment.map((p) => {
        const [a, b] = normal(poles.at(i - 1), p);
        const [c, d] = normal(p, poles[++i % poles.length]);
        const k =
          (entrance ? -bevel : bevel) / Math.max(0.45, 1 + a * c + b * d);
        return [p[0] + k * (a + c), p[1] + k * (b + d)];
      }),
    );
    const loft = new oc.BRepOffsetAPI_ThruSections(true, true, 1e-7);
    loft.CheckCompatibility(false);
    if (entrance) {
      loft.AddWire(path(offset, false));
      loft.AddWire(path(outline, false, zMin + bevel));
      loft.AddWire(path(outline, false, zMin + height));
    } else {
      loft.AddWire(path(outline, false));
      loft.AddWire(path(outline, false, zMin + height - bevel));
      loft.AddWire(path(offset, false, zMin + height));
    }
    return loft.Shape();
  }
  const [outer, ...inner] = spec.loops;
  const face = new oc.BRepBuilderAPI_MakeFace(path(outer, false), true);
  for (const loop of inner) face.Add(path(loop, true));
  for (const [center, r] of spec.bores) {
    const axis = new oc.gp_Ax2(point(center), new oc.gp_Dir(0, 0, -1));
    const edge = new oc.BRepBuilderAPI_MakeEdge(new oc.gp_Circ(axis, r));
    face.Add(new oc.BRepBuilderAPI_MakeWire(edge.Edge()).Wire());
  }
  const prism = new oc.BRepPrimAPI_MakePrism(
    face.Face(),
    new oc.gp_Vec(0, 0, spec.height),
    false,
    true,
  );
  if (!spec.bevel) return prism.Shape();
  const bevel = new oc.BRepFilletAPI_MakeChamfer(prism.Shape());
  for (const end of [prism.FirstShape(), prism.LastShape()]) {
    const edges = new oc.TopExp_Explorer(end, oc.TopAbs_ShapeEnum.TopAbs_EDGE);
    for (; edges.More(); edges.Next()) {
      const e = oc.TopoDS.Edge(edges.Current());
      if (!bevel.Contour(e)) bevel.Add(spec.bevel, e);
    }
  }
  return bevel.Shape();
}

function sweptWire(oc, { segments, radius }) {
  const wire = new oc.BRepBuilderAPI_MakeWire();
  for (const segment of segments) {
    const poles = new oc.NCollection_Array1_gp_Pnt(1, segment.length);
    segment.forEach((p, i) => poles.SetValue(i + 1, new oc.gp_Pnt(...p)));
    wire.Add(
      new oc.BRepBuilderAPI_MakeEdge(new oc.Geom_BezierCurve(poles)).Edge(),
    );
  }
  const [a, b] = segments[0];
  const axis = new oc.gp_Ax2(
    new oc.gp_Pnt(...a),
    new oc.gp_Dir(...a.map((v, i) => b[i] - v)),
  );
  const edge = new oc.BRepBuilderAPI_MakeEdge(new oc.gp_Circ(axis, radius));
  const circle = new oc.BRepBuilderAPI_MakeWire(edge.Edge());
  const face = new oc.BRepBuilderAPI_MakeFace(circle.Wire(), true);
  return new oc.BRepOffsetAPI_MakePipe(wire.Wire(), face.Face()).Shape();
}

// Corresponding crest and root arcs follow one continuous lead. Run the
// thread out to a round land at both ends to join the turned shank.
function thread(oc, { minor, major, pitch, zMin, turns }) {
  const sewing = new oc.BRepBuilderAPI_Sewing(1e-6);
  // Short lofts avoid OCC's section limit; share the boundary wire so
  // adjacent spans sew without an internal face or a break in the lead.
  function segment() {
    const loft = new oc.BRepOffsetAPI_ThruSections(false, false, 1e-6);
    loft.CheckCompatibility(false);
    loft.SetMaxDegree(5);
    return loft;
  }
  let loft = segment();
  const steps = 10 * turns;
  const stations = [
    [0, 0],
    [0.1, 0],
    [0.275, 0.5],
    [0.45, 1],
    [0.55, 1],
    [0.725, 0.5],
    [0.9, 0],
    [1, 0],
  ];
  for (let i = 0; i <= steps; i++) {
    const wire = new oc.BRepBuilderAPI_MakeWire();
    const angle = ((i * 2 * Math.PI) / 10) * Math.sign(pitch);
    const z = zMin + (Math.abs(pitch) * i) / 10;
    const rise = (major - minor) * Math.min(1, i / 6, (steps - i) / 6);
    const pole = ([phase, level], radial, tangent) => {
      const a = angle + phase * 2 * Math.PI;
      const r = minor + rise * level;
      const x = r + radial,
        y = r * tangent;
      return new oc.gp_Pnt(
        x * Math.cos(a) - y * Math.sin(a),
        x * Math.sin(a) + y * Math.cos(a),
        z,
      );
    };
    for (let j = 1; j < stations.length; j++) {
      const a = stations[j - 1],
        b = stations[j];
      const dr = (rise * (b[1] - a[1])) / 3;
      const k = (4 / 3) * Math.tan(((b[0] - a[0]) * Math.PI) / 2);
      const poles = new oc.NCollection_Array1_gp_Pnt(1, 4);
      poles.SetValue(1, pole(a, 0, 0));
      poles.SetValue(2, pole(a, dr, k));
      poles.SetValue(3, pole(b, -dr, -k));
      poles.SetValue(4, pole(b, 0, 0));
      wire.Add(
        new oc.BRepBuilderAPI_MakeEdge(new oc.Geom_BezierCurve(poles)).Edge(),
      );
      poles.delete();
    }
    const section = wire.Wire();
    loft.AddWire(section);
    if (i === 0 || i === steps) {
      const face = new oc.BRepBuilderAPI_MakeFace(section, true).Face();
      if (!i) face.Reverse();
      sewing.Add(face);
    }
    if (i && (i % 40 === 0 || i === steps)) {
      sewing.Add(loft.Shape());
      loft.delete();
      if (i !== steps) {
        loft = segment();
        loft.AddWire(section);
      }
    }
    wire.delete();
  }
  sewing.Perform();
  const shell = oc.TopoDS.Shell(sewing.SewedShape());
  const solid = new oc.BRepBuilderAPI_MakeSolid(shell).Solid();
  sewing.delete();
  return solid;
}

export function buildSolid(oc, spec) {
  switch (spec.op) {
    case "thread":
      return thread(oc, spec);
    case "wire":
      return sweptWire(oc, spec);
    case "aperture":
    case "anglage":
    case "profile":
      return makeProfile(oc, spec);
    case "ribbon":
      return makeRibbon(oc, spec);
    case "prism": {
      const outerRaw = cleanLoop(spec.outline);
      const outer =
        signedArea(outerRaw) < 0 ? [...outerRaw].reverse() : outerRaw;
      const faceMaker = new oc.BRepBuilderAPI_MakeFace(
        makeWire2D(oc, outer, spec.zMin),
        true,
      );
      for (const h of spec.holes || []) {
        const innerRaw = cleanLoop(h);
        if (innerRaw.length < 3) continue;
        const inner =
          signedArea(innerRaw) > 0 ? [...innerRaw].reverse() : innerRaw;
        faceMaker.Add(makeWire2D(oc, inner, spec.zMin));
      }
      const fixer = new oc.ShapeFix_Face(faceMaker.Face());
      fixer.Perform();
      return new oc.BRepPrimAPI_MakePrism(
        fixer.Face(),
        new oc.gp_Vec(0, 0, spec.height),
        false,
        true,
      ).Shape();
    }

    case "cylinder": {
      const ax = new oc.gp_Ax2(
        new oc.gp_Pnt(spec.x, spec.y, spec.zMin),
        new oc.gp_Dir(0, 0, 1),
      );
      const outer = new oc.BRepPrimAPI_MakeCylinder(
        ax,
        spec.radius,
        spec.height,
      ).Shape();
      if (spec.bore > 1e-5) {
        const innerAx = new oc.gp_Ax2(
          new oc.gp_Pnt(spec.x, spec.y, spec.zMin - 0.1),
          new oc.gp_Dir(0, 0, 1),
        );
        const inner = new oc.BRepPrimAPI_MakeCylinder(
          innerAx,
          spec.bore,
          spec.height + 0.2,
        ).Shape();
        return new oc.BRepAlgoAPI_Cut(outer, inner).Shape();
      }
      return outer;
    }

    case "along-x": {
      const transform = new oc.gp_Trsf();
      transform.SetRotation(
        new oc.gp_Ax1(new oc.gp_Pnt(0, 0, 0), new oc.gp_Dir(0, 1, 0)),
        Math.PI / 2,
      );
      transform.SetTranslationPart(new oc.gp_Vec(0, 0, spec.z));
      return new oc.BRepBuilderAPI_Transform(
        buildSolid(oc, spec.solid),
        transform,
        true,
      ).Shape();
    }
    case "revolve": {
      const clean = cleanLoop(spec.profile);
      const alongX = spec.axis === "x";
      const point = ([r, distance]) =>
        alongX
          ? new oc.gp_Pnt(spec.x + distance, spec.y + r, spec.z)
          : new oc.gp_Pnt(spec.x + r, spec.y, spec.z + distance);
      const mk = new oc.BRepBuilderAPI_MakeWire();
      for (let i = 0; i < clean.length; i++) {
        const a = clean[i],
          b = clean[(i + 1) % clean.length];
        const edge = new oc.BRepBuilderAPI_MakeEdge(point(a), point(b));
        mk.Add(edge.Edge());
      }
      const face = new oc.BRepBuilderAPI_MakeFace(mk.Wire(), true).Face();
      const fixer = new oc.ShapeFix_Face(face);
      fixer.Perform();
      const axis = new oc.gp_Ax1(
        new oc.gp_Pnt(spec.x, spec.y, spec.z),
        alongX ? new oc.gp_Dir(1, 0, 0) : new oc.gp_Dir(0, 0, 1),
      );
      return new oc.BRepPrimAPI_MakeRevol(fixer.Face(), axis).Shape();
    }

    case "fuse": {
      const built = spec.items.map((item) => buildSolid(oc, item));
      if (built.length === 1) return built[0];
      // Compound keeps disjoint/touching sub-solids fast & exact while preserving solid validity
      const comp = new oc.TopoDS_Compound();
      const builder = new oc.TopoDS_Builder();
      builder.MakeCompound(comp);
      for (const s of built) builder.Add(comp, s);
      return comp;
    }

    case "cut": {
      let acc;
      if (spec.base.op === "fuse") {
        const items = spec.base.items.map((item) => buildSolid(oc, item));
        acc = items[0];
        for (let i = 1; i < items.length; i++) {
          acc = new oc.BRepAlgoAPI_Fuse(acc, items[i]).Shape();
        }
      } else {
        acc = buildSolid(oc, spec.base);
      }
      for (const tool of spec.tools) {
        acc = new oc.BRepAlgoAPI_Cut(acc, buildSolid(oc, tool)).Shape();
      }
      return acc;
    }

    case "transform": {
      return new oc.BRepBuilderAPI_Transform(
        buildSolid(oc, spec.solid),
        makeTransform(oc, spec),
        true,
      ).Shape();
    }

    case "paint":
      return buildSolid(oc, spec.solid);

    default:
      throw new Error(`Unknown solid op: ${spec.op}`);
  }
}

function makeTransform(oc, spec) {
  const trsf = new oc.gp_Trsf();
  if (Math.abs(spec.rz) > 1e-12) {
    const rot = new oc.gp_Trsf();
    rot.SetRotation(
      new oc.gp_Ax1(new oc.gp_Pnt(0, 0, 0), new oc.gp_Dir(0, 0, 1)),
      spec.rz,
    );
    trsf.Multiply(rot);
  }
  if (
    Math.abs(spec.x) > 1e-12 ||
    Math.abs(spec.y) > 1e-12 ||
    Math.abs(spec.z) > 1e-12
  ) {
    const trans = new oc.gp_Trsf();
    trans.SetTranslation(new oc.gp_Vec(spec.x, spec.y, spec.z));
    trans.Multiply(trsf);
    return trans;
  }
  return trsf;
}

export function measureVolume(oc, shape) {
  const props = new oc.GProp_GProps();
  oc.BRepGProp.VolumeProperties(shape, props);
  return Math.max(0, props.Mass());
}

export function boundingBox(oc, shape) {
  const box = new oc.Bnd_Box();
  oc.BRepBndLib.Add(shape, box, false);
  if (box.IsVoid()) throw Error("Empty shape");
  const cMin = box.CornerMin();
  const cMax = box.CornerMax();
  return {
    xMin: cMin.X(),
    yMin: cMin.Y(),
    zMin: cMin.Z(),
    xMax: cMax.X(),
    yMax: cMax.Y(),
    zMax: cMax.Z(),
  };
}

export const apart = (a, b) =>
  ["x", "y", "z"].some(
    (k) => a[k + "Max"] < b[k + "Min"] || b[k + "Max"] < a[k + "Min"],
  );

export const threaded = (spec) =>
  JSON.stringify(spec).includes('"op":"thread"');

// Threads hold nearly all of a screw's triangles and are rarely seen. Meshing
// the other faces first fixes the shared edges, so the coarse thread still seals.
function meshThreaded(oc, shape) {
  const exp = new oc.TopExp_Explorer(shape, oc.TopAbs_ShapeEnum.TopAbs_FACE);
  for (; exp.More(); exp.Next()) {
    const face = oc.TopoDS.Face(exp.Current());
    const type = new oc.BRepAdaptor_Surface(face, false).GetType();
    if (type !== oc.GeomAbs_SurfaceType.GeomAbs_BSplineSurface)
      new oc.BRepMesh_IncrementalMesh(face, 0.006, false, 0.14, false);
  }
  new oc.BRepMesh_IncrementalMesh(shape, 0.02, false, 0.35, false);
}

export function tessellateShape(oc, shape, coarseThreads = false) {
  if (coarseThreads) meshThreaded(oc, shape);
  else new oc.BRepMesh_IncrementalMesh(shape, 0.006, false, 0.14, false);
  const exp = new oc.TopExp_Explorer(shape, oc.TopAbs_ShapeEnum.TopAbs_FACE);
  const positions = [];
  const indices = [];
  let vertexOffset = 0;
  let faceCount = 0;

  while (exp.More()) {
    const face = oc.TopoDS.Face(exp.Current());
    faceCount++;
    const loc = new oc.TopLoc_Location();
    const tri = oc.BRep_Tool.Triangulation(face, loc, 0);
    if (tri) {
      const nbNodes = tri.NbNodes();
      const nbTris = tri.NbTriangles();
      const trsf = loc.Transformation();
      const reversed =
        face.Orientation() === oc.TopAbs_Orientation.TopAbs_REVERSED;
      for (let i = 1; i <= nbNodes; i++) {
        const pt = tri.Node(i).Transformed(trsf);
        positions.push(pt.X(), pt.Y(), pt.Z());
      }
      for (let i = 1; i <= nbTris; i++) {
        const t = tri.Triangle(i);
        const i1 = t.Value(1) - 1 + vertexOffset;
        const i2 = t.Value(2) - 1 + vertexOffset;
        const i3 = t.Value(3) - 1 + vertexOffset;
        if (reversed) indices.push(i1, i3, i2);
        else indices.push(i1, i2, i3);
      }
      vertexOffset += nbNodes;
    }
    exp.Next();
  }

  return {
    positions: new Float32Array(positions),
    indices: new Uint32Array(indices),
    faceCount,
  };
}

export function exportStep(oc, shapes) {
  const comp = new oc.TopoDS_Compound();
  const builder = new oc.TopoDS_Builder();
  builder.MakeCompound(comp);
  for (const s of shapes) builder.Add(comp, s);
  const writer = new oc.STEPControl_Writer();
  writer.Transfer(comp, oc.STEPControl_StepModelType.STEPControl_AsIs);
  const path = "/st-36.step";
  writer.Write(path);
  const bytes = oc.FS.readFile(path);
  oc.FS.unlink(path);
  writer.delete();
  builder.delete();
  comp.delete();
  return bytes;
}
