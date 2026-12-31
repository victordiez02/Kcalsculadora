import type { AlimentoId } from "./alimentos";

export type Momento = "Desayuno" | "Media mañana" | "Comida" | "Merienda" | "Cena";

export interface Plato {
  id: string;
  nombre: string;
  momentos: Momento[];
  minutos: number;
  /** En un cuenco, el primer ingrediente llena el fondo. */
  cuenco?: boolean;
  /** Proporciones de partida; los gramos finales los ajusta `ajustarDia`. */
  ingredientes: [AlimentoId, number][];
  preparacion: string;
}

const principales: Momento[] = ["Comida", "Cena"];
const tentempie: Momento[] = ["Media mañana", "Merienda"];

/** Platos de ejemplo del mock. En la aplicación final los propondrá la IA. */
export const PLATOS: Plato[] = [
  // Desayunos
  {
    id: "skyr-avena",
    nombre: "Skyr con avena y frutos rojos",
    momentos: ["Desayuno"],
    minutos: 5,
    cuenco: true,
    ingredientes: [
      ["skyr", 220],
      ["avena", 50],
      ["frutosRojos", 100],
      ["nueces", 10],
    ],
    preparacion: "Sirve el skyr, reparte la avena por encima y termina con la fruta y las nueces.",
  },
  {
    id: "tostadas-aguacate-huevo",
    nombre: "Tostadas con aguacate y huevo",
    momentos: ["Desayuno"],
    minutos: 12,
    ingredientes: [
      ["pan", 90],
      ["huevo", 110],
      ["aguacate", 40],
      ["tomate", 80],
    ],
    preparacion: "Cuece los huevos 8 minutos. Tuesta el pan, extiende el aguacate y corónalo.",
  },
  {
    id: "gachas-platano",
    nombre: "Gachas de avena con plátano",
    momentos: ["Desayuno"],
    minutos: 8,
    cuenco: true,
    ingredientes: [
      ["avena", 60],
      ["platano", 110],
      ["skyr", 120],
      ["almendras", 10],
    ],
    preparacion: "Cuece la avena con agua a fuego suave 5 minutos y mézclala con el skyr.",
  },
  {
    id: "tostadas-pavo-tomate",
    nombre: "Tostadas con pavo y tomate",
    momentos: ["Desayuno", "Merienda"],
    minutos: 8,
    ingredientes: [
      ["pan", 90],
      ["pavo", 70],
      ["tomate", 100],
      ["aceite", 5],
    ],
    preparacion: "Tuesta el pan, ralla el tomate con el aceite y reparte el pavo a la plancha.",
  },
  {
    id: "quinoa-frutas",
    nombre: "Quinoa templada con plátano y frutos rojos",
    momentos: ["Desayuno"],
    minutos: 18,
    cuenco: true,
    ingredientes: [
      ["quinoa", 60],
      ["platano", 90],
      ["frutosRojos", 100],
    ],
    preparacion: "Lava la quinoa, cuécela 15 minutos y sírvela templada con la fruta.",
  },
  {
    id: "tortitas-pavo-aguacate",
    nombre: "Tortitas de maíz con pavo y aguacate",
    momentos: ["Desayuno", "Merienda", "Media mañana"],
    minutos: 7,
    ingredientes: [
      ["tortitas", 35],
      ["pavo", 80],
      ["aguacate", 35],
      ["tomate", 60],
    ],
    preparacion: "Marca el pavo a la plancha y móntalo sobre las tortitas con el aguacate.",
  },
  {
    id: "revuelto-espinacas",
    nombre: "Revuelto de espinacas con pan",
    momentos: ["Desayuno", "Cena"],
    minutos: 10,
    ingredientes: [
      ["huevo", 110],
      ["espinacas", 100],
      ["pan", 80],
      ["claras", 80],
    ],
    preparacion:
      "Saltea las espinacas, añade huevos y claras y remueve a fuego bajo hasta que cuaje.",
  },
  // Tentempiés
  {
    id: "yogur-nueces",
    nombre: "Yogur griego con manzana y nueces",
    momentos: tentempie,
    minutos: 3,
    cuenco: true,
    ingredientes: [
      ["yogur", 150],
      ["manzana", 100],
      ["nueces", 8],
    ],
    preparacion: "Corta la manzana en gajos finos y ponla sobre el yogur con las nueces.",
  },
  {
    id: "queso-batido-frutos",
    nombre: "Queso batido con frutos rojos",
    momentos: tentempie,
    minutos: 3,
    cuenco: true,
    ingredientes: [
      ["quesoFresco", 220],
      ["frutosRojos", 110],
      ["avena", 20],
    ],
    preparacion: "Mezcla el queso con la mitad de la fruta y deja el resto por encima.",
  },
  {
    id: "platano-almendras",
    nombre: "Plátano con almendras",
    momentos: tentempie,
    minutos: 1,
    ingredientes: [
      ["platano", 130],
      ["almendras", 15],
    ],
    preparacion: "Para llevar: solo tienes que pesar las almendras.",
  },
  {
    id: "hummus-zanahoria",
    nombre: "Hummus con zanahoria y tortitas",
    momentos: tentempie,
    minutos: 4,
    ingredientes: [
      ["hummus", 45],
      ["zanahoria", 100],
      ["tortitas", 25],
    ],
    preparacion: "Corta la zanahoria en bastones y úsala junto a las tortitas para mojar.",
  },
  {
    id: "fruta-fresca",
    nombre: "Naranja, manzana y frutos rojos",
    momentos: tentempie,
    minutos: 4,
    ingredientes: [
      ["naranja", 150],
      ["manzana", 100],
      ["frutosRojos", 60],
    ],
    preparacion: "Pela la naranja, corta todo en trozos y déjalo reposar unos minutos.",
  },
  // Comidas y cenas
  {
    id: "salmon-arroz-brocoli",
    nombre: "Salmón con arroz y brócoli",
    momentos: principales,
    minutos: 22,
    ingredientes: [
      ["salmon", 130],
      ["arroz", 70],
      ["brocoli", 150],
    ],
    preparacion:
      "Cuece el arroz y el brócoli. Marca el salmón 4 minutos por la piel y 2 por el otro lado.",
  },
  {
    id: "pollo-arroz-pimiento",
    nombre: "Pollo a la plancha con arroz y pimiento",
    momentos: principales,
    minutos: 20,
    ingredientes: [
      ["pollo", 160],
      ["arroz", 75],
      ["pimiento", 120],
      ["aceite", 8],
    ],
    preparacion: "Cuece el arroz. Saltea el pimiento en tiras y marca el pollo a fuego fuerte.",
  },
  {
    id: "lentejas-verduras",
    nombre: "Lentejas estofadas con verduras",
    momentos: ["Comida"],
    minutos: 40,
    cuenco: true,
    ingredientes: [
      ["lentejas", 90],
      ["zanahoria", 80],
      ["pimiento", 60],
      ["patata", 100],
      ["aceite", 8],
    ],
    preparacion:
      "Sofríe las verduras, añade lentejas y agua, y deja cocer 30 minutos a fuego suave.",
  },
  {
    id: "pasta-atun",
    nombre: "Macarrones con atún y tomate",
    momentos: ["Comida"],
    minutos: 15,
    ingredientes: [
      ["pasta", 90],
      ["atun", 110],
      ["tomate", 150],
      ["aceite", 8],
    ],
    preparacion: "Cuece la pasta. Saltea el tomate hasta que se abra y mézclalo todo con el atún.",
  },
  {
    id: "ternera-patata",
    nombre: "Ternera con patata y judías verdes",
    momentos: principales,
    minutos: 30,
    ingredientes: [
      ["ternera", 150],
      ["patata", 280],
      ["judias", 130],
      ["aceite", 6],
    ],
    preparacion: "Asa la patata en gajos a 200 °C. Cuece las judías y marca la ternera al final.",
  },
  {
    id: "cuscus-pollo",
    nombre: "Cuscús con pollo y calabacín",
    momentos: principales,
    minutos: 15,
    ingredientes: [
      ["cuscus", 70],
      ["pollo", 150],
      ["calabacin", 140],
      ["aceite", 8],
    ],
    preparacion: "Hidrata el cuscús 5 minutos. Saltea el calabacín con el pollo en dados.",
  },
  {
    id: "garbanzos-espinacas",
    nombre: "Garbanzos con espinacas",
    momentos: principales,
    minutos: 15,
    cuenco: true,
    ingredientes: [
      ["garbanzos", 260],
      ["espinacas", 130],
      ["tomate", 80],
      ["aceite", 8],
    ],
    preparacion: "Saltea las espinacas, añade tomate y garbanzos y deja que se unan 8 minutos.",
  },
  {
    id: "quinoa-gambas",
    nombre: "Quinoa con gambas y aguacate",
    momentos: principales,
    minutos: 20,
    ingredientes: [
      ["gambas", 170],
      ["quinoa", 70],
      ["aguacate", 45],
      ["tomate", 90],
    ],
    preparacion: "Cuece la quinoa y enfríala. Saltea las gambas 2 minutos y mézclalo todo.",
  },
  {
    id: "merluza-patata",
    nombre: "Merluza al horno con patata",
    momentos: ["Cena", "Comida"],
    minutos: 30,
    ingredientes: [
      ["merluza", 200],
      ["patata", 230],
      ["judias", 120],
      ["aceite", 10],
    ],
    preparacion: "Hornea la patata en rodajas 20 minutos, pon la merluza encima y deja 10 más.",
  },
  {
    id: "tortilla-ensalada",
    nombre: "Tortilla de calabacín con pan",
    momentos: ["Cena"],
    minutos: 18,
    ingredientes: [
      ["huevo", 110],
      ["claras", 100],
      ["calabacin", 150],
      ["pan", 70],
    ],
    preparacion:
      "Dora el calabacín, mézclalo con los huevos y las claras y cuaja por los dos lados.",
  },
  {
    id: "pavo-boniato",
    nombre: "Pavo con boniato asado y brócoli",
    momentos: principales,
    minutos: 30,
    ingredientes: [
      ["pavo", 160],
      ["boniato", 220],
      ["brocoli", 130],
      ["aceite", 8],
    ],
    preparacion:
      "Asa el boniato en dados a 200 °C. Cuece el brócoli y marca el pavo en la plancha.",
  },
  {
    id: "tofu-arroz",
    nombre: "Tofu dorado con arroz y verduras",
    momentos: principales,
    minutos: 20,
    ingredientes: [
      ["tofu", 170],
      ["arroz", 65],
      ["zanahoria", 80],
      ["brocoli", 100],
    ],
    preparacion: "Seca bien el tofu y dóralo en dados. Saltea la verdura y sírvelo con el arroz.",
  },
  {
    id: "ensalada-feta",
    nombre: "Ensalada de pollo, garbanzos y feta",
    momentos: principales,
    minutos: 12,
    ingredientes: [
      ["pollo", 120],
      ["garbanzos", 170],
      ["espinacas", 70],
      ["feta", 25],
      ["tomate", 100],
    ],
    preparacion: "Marca el pollo en tiras y mézclalo con el resto. Desmiga el feta al final.",
  },
];

const porId = new Map(PLATOS.map((p) => [p.id, p]));

export function plato(id: string): Plato {
  const encontrado = porId.get(id);
  if (!encontrado) throw new Error(`No existe el plato «${id}».`);
  return encontrado;
}
