#!/usr/bin/env python3
"""Independent oracle for osm/pbf/bin/pbf_stats.exe.

Reads an .osm.pbf file record by record, with a hand-written protobuf
decoder (stdlib only: struct, zlib), and prints the same statistics as
pbf_stats, line for line, minus the timing lines (prefix "time.").

Written from the format definition (fileformat.proto, osmformat.proto),
not from the OCaml decoder: one generic field iterator, Python integers
masked to 64 bits where the format says int64.

Usage: oracle.py FILE.osm.pbf
"""

import struct
import sys
import zlib

MASK64 = (1 << 64) - 1


class Bad(Exception):
    pass


def varint(buf, pos, end):
    """Unsigned varint at buf[pos:end]. Returns (value, new_pos)."""
    value = 0
    shift = 0
    while True:
        if pos >= end:
            raise Bad("truncated varint")
        byte = buf[pos]
        pos += 1
        value |= (byte & 0x7F) << shift
        if byte < 0x80:
            return value, pos
        shift += 7
        if shift > 63:
            raise Bad("varint longer than 10 bytes")


def signed64(v):
    """Two's complement reading of a 64-bit varint (int32/int64 fields)."""
    v &= MASK64
    return v - (1 << 64) if v >> 63 else v


def unzigzag(v):
    return (v >> 1) ^ -(v & 1)


def message(buf, pos, end):
    """Iterate over the fields of a message: (number, wire type, value).

    The value is an int for wire types 0, 1 and 5, and a (start, stop)
    pair of positions for wire type 2."""
    while pos < end:
        key, pos = varint(buf, pos, end)
        number = key >> 3
        wire = key & 7
        if wire == 0:
            value, pos = varint(buf, pos, end)
        elif wire == 1:
            if end - pos < 8:
                raise Bad("truncated fixed64")
            value = struct.unpack_from("<Q", buf, pos)[0]
            pos += 8
        elif wire == 5:
            if end - pos < 4:
                raise Bad("truncated fixed32")
            value = struct.unpack_from("<I", buf, pos)[0]
            pos += 4
        elif wire == 2:
            length, pos = varint(buf, pos, end)
            if length > end - pos:
                raise Bad("truncated length-delimited field")
            value = (pos, pos + length)
            pos += length
        else:
            raise Bad("unsupported wire type %d" % wire)
        yield number, wire, value


def packed(buf, span):
    """All varints of a packed field."""
    out = []
    pos, end = span
    while pos < end:
        v, pos = varint(buf, pos, end)
        out.append(v)
    return out


def delta(values):
    """Undo zigzag + delta coding."""
    out = []
    acc = 0
    for v in values:
        acc += unzigzag(v)
        out.append(acc)
    return out


# ---------------------------------------------------------------------------
# Statistics


class Acc:
    """min / max / xor / wrapping sum of a stream of signed integers."""

    def __init__(self):
        self.min = None
        self.max = None
        self.xor = 0
        self.sum = 0

    def add(self, v):
        if self.min is None or v < self.min:
            self.min = v
        if self.max is None or v > self.max:
            self.max = v
        self.xor ^= v & MASK64
        self.sum = (self.sum + v) & MASK64


class Kind:
    def __init__(self, name):
        self.name = name
        self.count = 0
        self.tagged = 0
        self.tags = 0
        self.tag_crc = 0
        self.ids = Acc()

    def element(self, eid, tags, strings):
        self.count += 1
        self.ids.add(eid)
        if tags:
            self.tagged += 1
        for k, v in tags:
            self.tags += 1
            crc = zlib.crc32(strings[k] + b"\0" + strings[v])
            self.tag_crc = (self.tag_crc + crc) & MASK64


KIND_RANK = {"node": 0, "way": 1, "relation": 2}


class Stats:
    def __init__(self):
        self.blobs = 0
        self.nodes = Kind("node")
        self.ways = Kind("way")
        self.relations = Kind("relation")
        self.lon = Acc()
        self.lat = Acc()
        self.refs = Acc()
        self.nrefs = 0
        self.members = Acc()
        self.member_kinds = [0, 0, 0]
        self.role_crc = 0
        self.prev = None  # (kind, id)
        self.violation = None
        self.block = 0

    def order(self, kind, eid):
        if self.violation is None and self.prev is not None:
            pkind, pid = self.prev
            if KIND_RANK[kind] < KIND_RANK[pkind] or (kind == pkind and eid <= pid):
                self.violation = "block %d: %s %d after %s %d" % (
                    self.block, kind, eid, pkind, pid)
        self.prev = (kind, eid)


def coordinate(raw, offset, granularity):
    nano = offset + granularity * raw
    if nano % 100 != 0:
        raise Bad("coordinate not representable at 1e-7 degrees")
    v = nano // 100
    if not -(1 << 31) <= v < (1 << 31):
        raise Bad("coordinate out of int32 range")
    return v


def pairs(buf, keys_span, vals_span):
    keys = packed(buf, keys_span) if keys_span else []
    vals = packed(buf, vals_span) if vals_span else []
    if len(keys) != len(vals):
        raise Bad("keys/vals length mismatch")
    return list(zip(keys, vals))


def node(st, eid, lon, lat, tags, strings):
    st.order("node", eid)
    st.nodes.element(eid, tags, strings)
    st.lon.add(lon)
    st.lat.add(lat)


def dense_nodes(st, buf, span, strings, gran, lat_off, lon_off):
    ids = lats = lons = kv = None
    for number, wire, value in message(buf, *span):
        if number == 1:
            ids = packed(buf, value)
        elif number == 8:
            lats = packed(buf, value)
        elif number == 9:
            lons = packed(buf, value)
        elif number == 10:
            kv = [signed64(x) for x in packed(buf, value)]
    ids = delta(ids or [])
    lats = delta(lats or [])
    lons = delta(lons or [])
    if not (len(ids) == len(lats) == len(lons)):
        raise Bad("dense nodes: column length mismatch")
    j = 0
    for i, eid in enumerate(ids):
        tags = []
        if kv:
            while kv[j] != 0:
                tags.append((kv[j], kv[j + 1]))
                j += 2
            j += 1
        node(st, eid,
             coordinate(lons[i], lon_off, gran),
             coordinate(lats[i], lat_off, gran), tags, strings)


def plain_node(st, buf, span, strings, gran, lat_off, lon_off):
    eid = lat = lon = 0
    keys = vals = None
    for number, wire, value in message(buf, *span):
        if number == 1:
            eid = unzigzag(value)
        elif number == 2:
            keys = value
        elif number == 3:
            vals = value
        elif number == 8:
            lat = unzigzag(value)
        elif number == 9:
            lon = unzigzag(value)
    node(st, eid, coordinate(lon, lon_off, gran), coordinate(lat, lat_off, gran),
         pairs(buf, keys, vals), strings)


def way(st, buf, span, strings):
    eid = 0
    keys = vals = None
    refs = []
    for number, wire, value in message(buf, *span):
        if number == 1:
            eid = signed64(value)
        elif number == 2:
            keys = value
        elif number == 3:
            vals = value
        elif number == 8:
            refs = delta(packed(buf, value))
    st.order("way", eid)
    st.ways.element(eid, pairs(buf, keys, vals), strings)
    for r in refs:
        st.nrefs += 1
        st.refs.add(r)


def relation(st, buf, span, strings):
    eid = 0
    keys = vals = None
    roles = memids = types = []
    for number, wire, value in message(buf, *span):
        if number == 1:
            eid = signed64(value)
        elif number == 2:
            keys = value
        elif number == 3:
            vals = value
        elif number == 8:
            roles = [signed64(x) for x in packed(buf, value)]
        elif number == 9:
            memids = delta(packed(buf, value))
        elif number == 10:
            types = packed(buf, value)
    if not (len(roles) == len(memids) == len(types)):
        raise Bad("relation members: length mismatch")
    st.order("relation", eid)
    st.relations.element(eid, pairs(buf, keys, vals), strings)
    for role, mid, typ in zip(roles, memids, types):
        if typ > 2:
            raise Bad("bad member type")
        st.member_kinds[typ] += 1
        st.members.add(mid)
        st.role_crc = (st.role_crc + zlib.crc32(strings[role])) & MASK64


def primitive_block(st, buf):
    strings = []
    groups = []
    gran, lat_off, lon_off = 100, 0, 0
    end = len(buf)
    for number, wire, value in message(buf, 0, end):
        if number == 1:
            for n2, w2, v2 in message(buf, *value):
                if n2 == 1:
                    strings.append(bytes(buf[v2[0]:v2[1]]))
        elif number == 2:
            groups.append(value)
        elif number == 17:
            gran = signed64(value)
        elif number == 19:
            lat_off = signed64(value)
        elif number == 20:
            lon_off = signed64(value)
    for g in groups:
        for number, wire, value in message(buf, *g):
            if number == 1:
                plain_node(st, buf, value, strings, gran, lat_off, lon_off)
            elif number == 2:
                dense_nodes(st, buf, value, strings, gran, lat_off, lon_off)
            elif number == 3:
                way(st, buf, value, strings)
            elif number == 4:
                relation(st, buf, value, strings)


def blob_data(buf):
    raw = zdata = None
    raw_size = None
    for number, wire, value in message(buf, 0, len(buf)):
        if number == 1:
            raw = bytes(buf[value[0]:value[1]])
        elif number == 2:
            raw_size = value
        elif number == 3:
            zdata = bytes(buf[value[0]:value[1]])
        elif number in (4, 5, 6, 7):
            raise Bad("unsupported compression (field %d)" % number)
    if raw is not None:
        return raw
    if zdata is None:
        raise Bad("blob without data")
    out = zlib.decompress(zdata)
    if raw_size is not None and len(out) != raw_size:
        raise Bad("raw_size mismatch")
    return out


def header_block(buf):
    h = {"required": [], "optional": [], "bbox": None, "program": None}
    for number, wire, value in message(buf, 0, len(buf)):
        if number == 1:
            box = {}
            for n2, w2, v2 in message(buf, *value):
                box[n2] = unzigzag(v2)
            h["bbox"] = [box.get(i, 0) for i in (1, 2, 3, 4)]
        elif number == 4:
            h["required"].append(buf[value[0]:value[1]].decode())
        elif number == 5:
            h["optional"].append(buf[value[0]:value[1]].decode())
        elif number == 16:
            h["program"] = buf[value[0]:value[1]].decode()
    return h


def blobs(f):
    while True:
        prefix = f.read(4)
        if not prefix:
            return
        if len(prefix) < 4:
            raise Bad("truncated blob header length")
        (hlen,) = struct.unpack(">I", prefix)
        hbuf = f.read(hlen)
        btype = None
        datasize = 0
        for number, wire, value in message(hbuf, 0, len(hbuf)):
            if number == 1:
                btype = hbuf[value[0]:value[1]].decode()
            elif number == 3:
                datasize = value
        data = f.read(datasize)
        if len(data) != datasize:
            raise Bad("truncated blob")
        yield btype, data


def opt(v):
    return "none" if v is None else str(v)


def main(path):
    st = Stats()
    header = None
    with open(path, "rb") as f:
        for btype, data in blobs(f):
            if btype == "OSMHeader":
                header = header_block(blob_data(data))
            elif btype == "OSMData":
                primitive_block(st, blob_data(data))
                st.blobs += 1
                st.block += 1
    out = []
    p = out.append
    p("header.required_features: %s" % " ".join(header["required"]))
    p("header.optional_features: %s" % " ".join(header["optional"]))
    p("header.sort_type_then_id: %s"
      % ("yes" if "Sort.Type_then_ID" in header["optional"] else "no"))
    p("header.bbox: %s" % ("none" if header["bbox"] is None
                           else " ".join(str(x) for x in header["bbox"])))
    p("header.writing_program: %s" % opt(header["program"]))
    p("blocks: %d" % st.blobs)
    for k in (st.nodes, st.ways, st.relations):
        n = k.name + "s"
        p("%s.count: %d" % (n, k.count))
        p("%s.tagged: %d" % (n, k.tagged))
        p("%s.tags: %d" % (n, k.tags))
        p("%s.tags_crc_sum: %d" % (n, k.tag_crc))
        p("%s.id_min: %s" % (n, opt(k.ids.min)))
        p("%s.id_max: %s" % (n, opt(k.ids.max)))
        p("%s.id_xor: %d" % (n, signed64(k.ids.xor)))
        p("%s.id_sum: %d" % (n, signed64(k.ids.sum)))
        if k is st.nodes:
            for name, a in (("lon", st.lon), ("lat", st.lat)):
                p("nodes.%s_min: %s" % (name, opt(a.min)))
                p("nodes.%s_max: %s" % (name, opt(a.max)))
                p("nodes.%s_xor: %d" % (name, signed64(a.xor)))
                p("nodes.%s_sum: %d" % (name, signed64(a.sum)))
        elif k is st.ways:
            p("ways.refs: %d" % st.nrefs)
            p("ways.refs_xor: %d" % signed64(st.refs.xor))
            p("ways.refs_sum: %d" % signed64(st.refs.sum))
        else:
            p("relations.members: %d" % sum(st.member_kinds))
            p("relations.members.node: %d" % st.member_kinds[0])
            p("relations.members.way: %d" % st.member_kinds[1])
            p("relations.members.relation: %d" % st.member_kinds[2])
            p("relations.members_xor: %d" % signed64(st.members.xor))
            p("relations.members_sum: %d" % signed64(st.members.sum))
            p("relations.roles_crc_sum: %d" % st.role_crc)
    p("order: %s" % ("ok" if st.violation is None else st.violation))
    sys.stdout.write("\n".join(out) + "\n")


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.stderr.write(__doc__)
        sys.exit(2)
    main(sys.argv[1])
