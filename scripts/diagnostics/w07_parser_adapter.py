# Parser-specific adapters. Only write restricted content to w07_private.
import argparse, json, pathlib, time, subprocess, os
from collections import defaultdict
from xml.etree import ElementTree as ET

p=argparse.ArgumentParser()
p.add_argument("parser",choices=["docling","mineru","grobid"])
a=p.parse_args()
root=pathlib.Path("w07_private")
root.mkdir(exist_ok=True)
audit=pathlib.Path("w07_diagnostics")
audit.mkdir(exist_ok=True)
results=[]
if a.parser=="docling":
    from docling.document_converter import DocumentConverter
    converter=DocumentConverter()
for pdf in sorted(pathlib.Path("w07_inputs").glob("PILOT*.pdf")):
    start=time.monotonic()
    entry={"id":pdf.stem,"parser":a.parser}
    try:
        pages=defaultdict(list)
        if a.parser=="docling":
            doc=converter.convert(pdf).document
            for page in sorted(doc.pages):
                pages[int(page)].append(doc.export_to_markdown(page_no=page))
        elif a.parser=="mineru":
            out=root/pdf.stem
            out.mkdir(exist_ok=True)
            with open(root/(pdf.stem+".log"),"w") as log:
                subprocess.run(["mineru","-p",str(pdf),"-o",str(out),"-b","pipeline","-m","auto"],stdout=log,stderr=log,check=True)
            matches=list(out.rglob("*_content_list.json"))
            if len(matches)!=1: raise ValueError("content list missing or ambiguous")
            for item in json.loads(matches[0].read_text()):
                n=int(item["page_idx"])+1
                parts=[item.get("text",""),item.get("table_body","")]
                for field in ["table_caption","table_footnote","img_caption","img_footnote"]:
                    v=item.get(field,[])
                    parts.extend(v if isinstance(v,list) else [v])
                pages[n].append("\n".join(str(x) for x in parts if x))
        else:
            import requests
            with pdf.open("rb") as f:
                r=requests.post("http://127.0.0.1:8070/api/processFulltextDocument",files={"input":f},data=[("teiCoordinates",x) for x in ["p","head","s","figure","ref","biblStruct","title","persName"]]+[("segmentSentences","1")],timeout=600)
            r.raise_for_status()
            (root/(pdf.stem+".tei.xml")).write_text(r.text)
            tree=ET.fromstring(r.content)
            ns={"t":"http://www.tei-c.org/ns/1.0"}
            # Sentence coordinates avoid assigning multi-page paragraphs to one page.
            for node in tree.findall(".//t:text//t:s",ns):
                coords=node.get("coords","")
                pg=sorted(set(int(c.split(",")[0]) for c in coords.split(";") if c and c.split(",")[0].isdigit()))
                content=" ".join("".join(node.itertext()).split())
                if content:
                    if len(pg)==1: pages[pg[0]].append(content)
                    else: pages[0].append(("Pages "+str(pg)+": " if pg else "")+content)
            for node in tree.findall(".//t:figure",ns):
                coords=node.get("coords","")
                pg=sorted(set(int(c.split(",")[0]) for c in coords.split(";") if c and c.split(",")[0].isdigit()))
                content=" ".join("".join(node.itertext()).split())
                if content: pages[pg[0] if len(pg)==1 else 0].append(content)
        info=subprocess.check_output(["pdfinfo",str(pdf)],text=True)
        n=int(next(x.split(":")[1] for x in info.splitlines() if x.startswith("Pages:")))
        if not pages or not any("".join(v).strip() for v in pages.values()): raise ValueError("empty extraction")
        if any(k<0 or k>n for k in pages): raise ValueError("invalid page index")
        doc="\n\n".join("=== PHYSICAL PDF PAGE %d ===\n%s"%(i,"\n".join(pages[i])) for i in range(1,n+1))
        if pages[0]: doc+="\n\n=== UNRESOLVED PAGE PROVENANCE ===\n"+"\n".join(pages[0])
        (root/(pdf.stem+".txt")).write_text(doc,encoding="utf-8")
        entry.update(status="ok",pages=n,nonempty_pages=sum(bool("".join(pages[i]).strip()) for i in range(1,n+1)),characters=len(doc),unresolved_characters=len("".join(pages[0])))
    except Exception as e:
        entry.update(status="failed",error_type=type(e).__name__)
        (root/(pdf.stem+".error.txt")).write_text(str(e))
    entry["seconds"]=round(time.monotonic()-start,3)
    results.append(entry)
    (audit/"parser_audit.json").write_text(json.dumps(results,indent=2))
    print(entry["id"],entry["status"],flush=True)
if len(results)!=10 or any(x["status"]!="ok" for x in results): raise SystemExit(1)
