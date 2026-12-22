import csv, io, subprocess, sys
cli, es = sys.argv[1:]
def run(*args):
    return list(csv.DictReader(io.StringIO(subprocess.check_output([cli,*args],text=True,encoding="utf-8"))))
cases=[("riesgo","aumenta","estado","","tension"),("sistema","aumenta","estado","","incremento"),
 ("a","falla","b","","degradacion"),("a","activa","b","","activacion"),
 ("a","reduce","b","","reduccion"),("a","mejora","b","","mejora"),
 ("a","confirma","b","","validacion"),("a","modula","estable","","estabilizacion"),
 ("a","modula","nuevo","","cualificacion"),("a","persiste","b","","persistencia"),
 ("a","altera","b","","alteracion"),("a","x","b","causa_apoya","causalidad"),
 ("a","x","b","","relacion_transformacional")]
for o,op,d,r,want in cases:
    row=run("--classify",o,op,d,r)[0]
    assert row["type"]==want,(op,row)
for text in ["La evidencia confirma la mejora del proceso.","La calma llega despues de la lluvia","", "Niño ve sol."]:
    row=run(es,text,"Que cambia?")[0]
    assert int(row["supported_arcs"])==0
    assert int(row["transformations"])>=int(row["validations"])
    assert len(run(es,text,"Que cambia?","--matrix"))==int(row["transformations"])
    assert len(run(es,text,"Que cambia?","--points"))==int(row["points"])
print("LSS-H07 deterministic cases PASS:",len(cases)+4)
