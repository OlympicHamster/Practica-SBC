"""
clp2ttl.py - Traduce la ontologia de CLIPS (defclass + definstances) a Turtle (.ttl)
para poder abrirla en Protege, pasar el razonador y generar los grafos.

Uso (desde la carpeta Practica-SBC):
    python herramientas/clp2ttl.py codigo/ontologia_practica2_limpia.clp ontologia_practica2_limpia.ttl

Es el camino inverso de owl2clips: el .clp es ahora la version de referencia
(tiene los cambios 11-19), y el .ttl se regenera a partir de el.

Correspondencia CLIPS -> OWL:
    defclass X (is-a Y)          -> owl:Class X, rdfs:subClassOf Y
    slot / multislot INSTANCE    -> owl:ObjectProperty (rango en RANGOS)
    slot / multislot otro tipo   -> owl:DatatypeProperty
    slot (no multislot)          -> ademas owl:FunctionalProperty (un solo valor)
    INTEGER / STRING / SYMBOL    -> xsd:int / xsd:string / xsd:boolean
    slot presente en 2+ clases   -> dominio = union de esas clases
    ([x] of Clase (slot valor))  -> owl:NamedIndividual de tipo Clase
"""

import sys

# --- Datos que el .clp no guarda y hay que dar a mano ---------------------

PREFIJO_ONTOLOGIA = "urn:webprotege:ontology:24591e16-54c0-4997-90e7-4f3ccb532b70"

# Rango de cada propiedad de objeto (en CLIPS solo pone "type INSTANCE").
RANGOS = {
    "contraindicado_para": "Condicion",
    "recomendado_para": "Condicion",
    "padece_de": "Condicion",
    "trabaja_objetivo": "Objetivo",
    "tiene_objetivo": "Objetivo",
    "se_compone_de": "Sesion",
    "se_le_asigna": "Programa",
    "tiene_calentamiento": "Ejercicio",
    "tiene_principal": "Ejercicio",
    "tiene_enfriamiento": "Ejercicio",
    "tiene_complementario": "ActividadComplementaria",
}

# Comentarios de las clases. CLIPS solo guarda el primero; el resto estaban
# en el .ttl original. Se actualizan los que habian quedado desfasados.
COMENTARIOS = {
    "Ejercicio": [
        "Ejercicio puede (0..N) tener relaciones: contraindicado_para y recomendado_para, atributo nombre es el nombre limpio (sin _, etc)",
        "fase admite: calentamiento, principal, enfriamiento, complementaria",
        "intensidad admite: baja/moderada",
        "material admite: ninguno, silla, pesas_ligeras, banda_elastica, bicicleta, piscina",
        "nivel_minimo admite: inicial/mejora/mantenimiento",
    ],
    "Programa": [
        "nivel_programa admite: inicial/mejora/mantenimiento",
        "intensidad_maxima admite: baja/moderada",
        "duracion_sesion admite: corta/media/larga",
    ],
    "Sesion": ["dia admite: 1..7"],
    "Usuario": [
        "Usuario de la aplicación. Puede tener relación (0..N) padece_de (condición)",
        "esfuerzo_percibido admite: 1..10 (escala de Borg modificada CR10)",
        "material_disponible admite: banda_elastica, pesas_ligeras, bicicleta, piscina",
    ],
}

TIPOS_XSD = {"INTEGER": "xsd:int", "STRING": "xsd:string", "SYMBOL": "xsd:boolean"}


# --- Lectura del .clp -----------------------------------------------------

def tokenizar(texto):
    """Separa el texto en parentesis, cadenas entre comillas y atomos.
    Ignora los comentarios que empiezan por ';'."""
    tokens, i, n = [], 0, len(texto)
    while i < n:
        c = texto[i]
        if c == ";":
            while i < n and texto[i] != "\n":
                i += 1
        elif c in "()":
            tokens.append(c)
            i += 1
        elif c == '"':
            j = i + 1
            while texto[j] != '"':
                j += 2 if texto[j] == "\\" else 1
            tokens.append(("STR", texto[i + 1:j]))
            i = j + 1
        elif c.isspace():
            i += 1
        else:
            j = i
            while j < n and not texto[j].isspace() and texto[j] not in '();"':
                j += 1
            tokens.append(texto[i:j])
            i = j
    return tokens


def leer_listas(tokens):
    """Convierte los tokens en listas anidadas (expresiones de CLIPS)."""
    pila, actual = [], []
    for t in tokens:
        if t == "(":
            pila.append(actual)
            actual = []
        elif t == ")":
            hecho = actual
            actual = pila.pop()
            actual.append(hecho)
        else:
            actual.append(t)
    return actual


def es_cadena(x):
    return isinstance(x, tuple) and x[0] == "STR"


def leer_ontologia(ruta):
    with open(ruta, encoding="utf-8") as f:
        expresiones = leer_listas(tokenizar(f.read()))

    clases, instancias = {}, []
    for e in expresiones:
        if not isinstance(e, list) or not e:
            continue
        if e[0] == "defclass":
            nombre, resto = e[1], e[2:]
            comentario = resto[0][1] if resto and es_cadena(resto[0]) else None
            padre, slots = None, []
            for parte in resto:
                if not isinstance(parte, list):
                    continue
                if parte[0] == "is-a":
                    padre = parte[1]
                elif parte[0] in ("slot", "multislot"):
                    tipo = next(p[1] for p in parte[2:] if isinstance(p, list) and p[0] == "type")
                    slots.append((parte[1], parte[0] == "multislot", tipo))
            clases[nombre] = {"padre": padre, "comentario": comentario, "slots": slots}
        elif e[0] == "definstances":
            for inst in e[2:]:
                if not isinstance(inst, list):
                    continue
                nombre = inst[0][1:-1]          # [baile_suave] -> baile_suave
                clase = inst[2]                 # ([x] of Clase ...)
                valores = [(s[0], s[1:]) for s in inst[3:] if isinstance(s, list)]
                instancias.append({"nombre": nombre, "clase": clase, "valores": valores})
    return clases, instancias


# --- Escritura del .ttl ---------------------------------------------------

def wp(nombre):
    return "webprotege:" + nombre


def literal(valor, tipo):
    if es_cadena(valor):
        return '"' + valor[1].replace("\\", "\\\\").replace('"', '\\"') + '"'
    if tipo == "INTEGER":
        return '"%s"^^xsd:int' % valor
    if tipo == "SYMBOL":
        return '"%s"^^xsd:boolean' % ("true" if valor == "TRUE" else "false")
    return '"%s"' % valor


def bloque(cabecera, sujeto, predicados):
    """Escribe un bloque con el formato de Protege: un predicado por linea,
    los valores multiples separados por comas."""
    lineas = ["###  http://webprotege.stanford.edu/" + cabecera]
    sangria = " " * (len(sujeto) + 1)
    partes = []
    for pred, objs in predicados:
        sangria_obj = " " * (len(sujeto) + 1 + len(pred) + 1)
        partes.append(pred + " " + (" ,\n" + sangria_obj).join(objs))
    lineas.append(sujeto + " " + (" ;\n" + sangria).join(partes) + " .")
    return "\n".join(lineas) + "\n\n\n"


def escribir_ttl(clases, instancias, ruta):
    # Cada propiedad: en que clases aparece, si es multiple y su tipo.
    props = {}
    for clase, info in clases.items():
        for nombre, multi, tipo in info["slots"]:
            p = props.setdefault(nombre, {"clases": [], "multi": multi, "tipo": tipo})
            p["clases"].append(clase)
            if p["tipo"] != tipo or p["multi"] != multi:
                sys.exit("El slot %s tiene definiciones distintas en varias clases" % nombre)

    def dominio(lista):
        if len(lista) == 1:
            return wp(lista[0])
        return "[ rdf:type owl:Class ; owl:unionOf ( %s ) ]" % " ".join(wp(c) for c in sorted(lista))

    out = []
    out.append("@prefix : <%s#> .\n" % PREFIJO_ONTOLOGIA)
    out.append("@prefix owl: <http://www.w3.org/2002/07/owl#> .\n")
    out.append("@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .\n")
    out.append("@prefix xml: <http://www.w3.org/XML/1998/namespace> .\n")
    out.append("@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .\n")
    out.append("@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .\n")
    out.append("@prefix webprotege: <http://webprotege.stanford.edu/> .\n")
    out.append("@base <%s#> .\n\n" % PREFIJO_ONTOLOGIA)
    out.append("<%s> rdf:type owl:Ontology .\n\n" % PREFIJO_ONTOLOGIA)

    seccion = lambda t: "#" * 65 + "\n#    " + t + "\n" + "#" * 65 + "\n\n"

    out.append(seccion("Object Properties"))
    for nombre in sorted(p for p in props if props[p]["tipo"] == "INSTANCE"):
        p = props[nombre]
        tipos = ["owl:ObjectProperty"] + ([] if p["multi"] else ["owl:FunctionalProperty"])
        out.append(bloque(nombre, wp(nombre), [
            ("rdf:type", tipos),
            ("rdfs:subPropertyOf", ["owl:topObjectProperty"]),
            ("rdfs:domain", [dominio(p["clases"])]),
            ("rdfs:range", [wp(RANGOS[nombre])]),
            ("rdfs:label", ['"%s"' % nombre]),
        ]))

    out.append(seccion("Data properties"))
    for nombre in sorted(p for p in props if props[p]["tipo"] != "INSTANCE"):
        p = props[nombre]
        tipos = ["owl:DatatypeProperty"] + ([] if p["multi"] else ["owl:FunctionalProperty"])
        out.append(bloque(nombre, wp(nombre), [
            ("rdf:type", tipos),
            ("rdfs:domain", [dominio(p["clases"])]),
            ("rdfs:range", [TIPOS_XSD[p["tipo"]]]),
            ("rdfs:label", ['"%s"' % nombre]),
        ]))

    out.append(seccion("Classes"))
    for nombre in sorted(c for c in clases if c != "Thing"):
        info = clases[nombre]
        preds = [("rdf:type", ["owl:Class"])]
        # Thing y USER son la raiz: no se escribe subClassOf (en OWL toda clase
        # ya es subclase de owl:Thing; escribirlo hace que owl2clips cree una
        # clase Thing de sobra).
        if info["padre"] not in ("USER", "Thing"):
            preds.append(("rdfs:subClassOf", [wp(info["padre"])]))
        comentarios = COMENTARIOS.get(nombre) or ([info["comentario"]] if info["comentario"] else [])
        if comentarios:
            preds.append(("rdfs:comment", ['"%s"' % c for c in comentarios]))
        preds.append(("rdfs:label", ['"%s"' % nombre]))
        out.append(bloque(nombre, wp(nombre), preds))

    out.append(seccion("Individuals"))
    for inst in sorted(instancias, key=lambda i: i["nombre"]):
        preds = [("rdf:type", ["owl:NamedIndividual", wp(inst["clase"])])]
        objeto, datos = [], []
        for slot, vals in inst["valores"]:
            if slot not in props:
                sys.exit("La instancia %s usa el slot %s, que no existe" % (inst["nombre"], slot))
            if props[slot]["tipo"] == "INSTANCE":
                objeto.append((wp(slot), [wp(v[1:-1]) for v in vals]))
            else:
                datos.append((wp(slot), [literal(v, props[slot]["tipo"]) for v in vals]))
        preds += objeto + datos
        preds.append(("rdfs:label", ['"%s"' % inst["nombre"]]))
        out.append(bloque(inst["nombre"], wp(inst["nombre"]), preds))

    with open(ruta, "w", encoding="utf-8", newline="\n") as f:
        f.write("".join(out).rstrip() + "\n")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    clases, instancias = leer_ontologia(sys.argv[1])
    escribir_ttl(clases, instancias, sys.argv[2])
    print("%d clases, %d instancias -> %s" % (len(clases) - ("Thing" in clases), len(instancias), sys.argv[2]))
