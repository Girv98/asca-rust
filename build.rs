use std::{env, fs};
use std::fs::File;
use std::io::{BufWriter, Write};
use std::path::Path;

// use indexmap::IndexMap;

// #[path = "src/word/seg.rs"]
// mod segment;

fn main() {
    println!("cargo::rerun-if-changed=build.rs");
    println!("cargo::rerun-if-changed=src/cardinals.json");
    println!("cargo::rerun-if-changed=src/diacritics.json");

    let path = Path::new(&env::var("OUT_DIR").unwrap()).join("codegen.rs");
    let mut file = BufWriter::new(File::create(&path).unwrap());

    { // CARDINALS_MAP: phf::OrderedMap<&'static str, Segment>>
        let cardinals_json = fs::read_to_string("src/cardinals.json")
            .expect("Failed to read src/cardinals.json");

        let parsed: serde_json::Value = serde_json::from_str(&cardinals_json)
            .expect("Failed to parse cardinals JSON");

        let mut map = phf_codegen::OrderedMap::new();

        let obj = parsed.as_object().expect("cardinals JSON must be type object");
        for (key, value) in obj {
            let mut seg = String::from("Segment { ");
            if let Some(val_obj) = value.as_object() {
                for (k, v) in val_obj {
                    match k.as_str() {
                        "class" => seg.push_str(&format!("{k}: Class({v}), ")),
                        "place" => {
                            if v.as_null().is_some() {
                                seg.push_str(&format!("{k}: Place(std::num::NonZero::new(0)), "))
                            } else {
                                seg.push_str(&format!("{k}: Place(std::num::NonZero::new({v})), "))
                            }
                        },
                        _ => {}
                    }
                }
            }
            seg.push('}');
            map.entry(key.as_str(), seg);
        }

        writeln!(
            &mut file,
            "pub static CARDINALS_MAP: phf::OrderedMap<&'static str, Segment> = {};",
            map.build()
        )
        .unwrap();
    }

    { // DIACRITICS
        let diacritics_json = fs::read_to_string("src/diacritics.json")
            .expect("Failed to read src/cardinals.json");

        let parsed: serde_json::Value = serde_json::from_str(&diacritics_json)
            .expect("Failed to parse JSON");

        
        let arr = parsed.as_array().expect("diacritics JSON must be type array");
        let len = arr.len();
        
        write!(&mut file, "const DIACRITICS: [Diacritic; {len}] = [").unwrap();
        for val in arr {
            write!(file, "{}", to_diacritic_string(val)).unwrap();
        }
        writeln!(file, "];").unwrap();
    }
}

fn to_diamods(obj: &serde_json::Map<String, serde_json::Value>) -> String {
    let mut nodes = [(); 8].map(|_| None);    // NodeKind::
    let mut feats = [(); 27].map(|_| None);   // FeatKind::

    for (k, v) in obj {
        let val = v.as_bool().expect("diacritic prereqs/payload value must be boolean");

        match k.as_str() {
            "Root"       => nodes[0] = Some(val),
            "Manner"     => nodes[1] = Some(val),
            "Laryngeal"  => nodes[2] = Some(val),
            "Place"      => nodes[3] = Some(val),
            "Labial"     => nodes[4] = Some(val),
            "Coronal"    => nodes[5] = Some(val),
            "Dorsal"     => nodes[6] = Some(val),
            "Pharyngeal" => nodes[7] = Some(val),

            "Consonantal"           => feats[ 0] = Some(val),
            "Sonorant"              => feats[ 1] = Some(val),
            "Syllabic"              => feats[ 2] = Some(val),
            "Continuant"            => feats[ 3] = Some(val),
            "Approximant"           => feats[ 4] = Some(val),
            "Lateral"               => feats[ 5] = Some(val),
            "Nasal"                 => feats[ 6] = Some(val),
            "DelayedRelease"        => feats[ 7] = Some(val),
            "Strident"              => feats[ 8] = Some(val),
            "Rhotic"                => feats[ 9] = Some(val),
            "Click"                 => feats[10] = Some(val),
            "Double"                => feats[11] = Some(val),
            "Voice"                 => feats[12] = Some(val),
            "SpreadGlottis"         => feats[13] = Some(val),
            "ConstrGlottis"         => feats[14] = Some(val),
            "Labiodental"           => feats[15] = Some(val),
            "Round"                 => feats[16] = Some(val),
            "Anterior"              => feats[17] = Some(val),
            "Distributed"           => feats[18] = Some(val),
            "Front"                 => feats[19] = Some(val),
            "Back"                  => feats[20] = Some(val),
            "High"                  => feats[21] = Some(val),
            "Low"                   => feats[22] = Some(val),
            "Tense"                 => feats[23] = Some(val),
            "Reduced"               => feats[24] = Some(val),
            "AdvancedTongueRoot"    => feats[25] = Some(val),
            "RetractedTongueRoot"   => feats[26] = Some(val),

            other => println!("cargo::error=Unknown diacritic map value '{other}'")
        }
    }

    let nodes = nodes.iter().map(|n| match n {
        Some(v) => match v {
            true  => "Some(BinMod::Positive)",
            false => "Some(BinMod::Negative)",
        },
        None => "None",
    });

    let feats = feats.iter().map(|n| match n {
        Some(v) => match v {
            true  => "Some(BinMod::Positive)",
            false => "Some(BinMod::Negative)",
        },
        None => "None",
    });

    let mut res = String::from("DiaMods{nodes:[");
    for n in nodes {
        res.push_str(n);
        res.push(',');
    }
    res.push_str("],feats:[");
    for f in feats {
        res.push_str(f);
        res.push(',');
    }
    res.push_str("]}");
    
    res
}

fn get_diacritic_null() -> String {
    let nodes = [(); 8].map(|_| "None"); 
    let feats = [(); 27].map(|_| "None");

    let mut res = String::from("DiaMods{nodes:[");
    for n in nodes {
        res.push_str(n);
        res.push(',');
    }
    res.push_str("],feats:[");
    for f in feats {
        res.push_str(f);
        res.push(',');
    }
    res.push_str("]}");
    
    res
}

fn to_diacritic_string(val: &serde_json::Value) -> String {
    let obj = val.as_object().expect("diacritic entries must be type object");

    let mut name = None;
    let mut diac = None;
    let mut preq = None;
    let mut payl = None;

    for (k, v) in obj {
        match k.as_str() {
            "name" => name = match v {
                serde_json::Value::String(s) => Some(s),
                _ => panic!("Diacritic name must be type string")
            },
            "diacrit" => diac = match v {
                serde_json::Value::String(s) => Some(s),
                _ => panic!("Diacritic value must be type string")
            },
            "prereqs" => preq = match v {
                serde_json::Value::Null => Some(get_diacritic_null()),
                serde_json::Value::Object(o) => Some(to_diamods(o)),
                _ => panic!("Diacritic prereqs must be type obj or null")
            },
            "payload" => payl = match v {
                serde_json::Value::Null => Some(get_diacritic_null()),
                serde_json::Value::Object(o) => Some(to_diamods(o)),
                _ => panic!("Diacritic payload must be type obj or null")
            },
            other => println!("cargo::warning=Unknown diacritic map key '{other}'")
        }
    }

    let name = name.expect("Diacritic must have name");
    let diac = diac.expect("Diacritic must have diacritic");
    let preq = preq.unwrap_or(get_diacritic_null());
    let payl = payl.unwrap_or(get_diacritic_null());

    format!("Diacritic{{name:\"{name}\",diacrit:'{diac}',prereqs:{preq},payload:{payl}}},")
}