import sys
from fontTools.ttLib import TTFont
from fontTools.ttLib.tables import otTables as T
from fontTools.ttLib.ttFont import newTable
src,dst,fam=sys.argv[1:4]
f=TTFont(src); cm=f.getBestCmap()
gpos=f['GPOS'].table
# kern-Lookups finden
kl=set()
for fr in gpos.FeatureList.FeatureRecord:
    if fr.FeatureTag=='kern': kl.update(fr.Feature.LookupListIndex)
idx=min(i for i in kl if any((s.ExtSubTable if s.LookupType==9 else s).LookupType==2 for s in gpos.LookupList.Lookup[i].SubTable))
lk=gpos.LookupList.Lookup[idx]
adj={('a','r'):-22,('r','t'):28}
by={}
for (l,r),v in adj.items(): by.setdefault(cm[ord(l)],{})[cm[ord(r)]]=v
st=T.PairPos(); st.Format=1
st.Coverage=T.Coverage(); st.Coverage.glyphs=sorted(by,key=f.getGlyphID)
st.ValueFormat1=4; st.ValueFormat2=0
st.PairSet=[]
for g in st.Coverage.glyphs:
    ps=T.PairSet(); ps.PairValueRecord=[]
    for g2 in sorted(by[g],key=f.getGlyphID):
        pv=T.PairValueRecord(); pv.SecondGlyph=g2
        pv.Value1=T.ValueRecord(); pv.Value1.XAdvance=by[g][g2]
        pv.Value2=None
        ps.PairValueRecord.append(pv)
    ps.PairValueCount=len(ps.PairValueRecord)
    st.PairSet.append(ps)
st.PairSetCount=len(st.PairSet)
first=lk.SubTable[0]
if first.LookupType==9:
    ext=T.ExtensionPos(); ext.Format=1; ext.ExtensionLookupType=2; ext.ExtSubTable=st
    st.LookupType=2; st=ext; st.LookupType=9
else: st.LookupType=2
lk.SubTable.insert(0,st); lk.SubTableCount=len(lk.SubTable)
# Umbenennen (OFL: reservierter Name "Source")
sub=fam.replace(' ','')
for rec in f['name'].names:
    if rec.nameID in (1,16): rec.string=fam
    elif rec.nameID==4: rec.string=fam+' '+(f['name'].getDebugName(2) or '')
    elif rec.nameID==6: rec.string=sub+'-'+(f['name'].getDebugName(2) or 'Regular').replace(' ','')
    elif rec.nameID in (3,): rec.string=sub+' '+rec.toUnicode()
f.flavor='woff2'; f.save(dst)
