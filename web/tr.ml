open Js_of_ocaml

(* English, French. *)
let texts =
  [
    ("Close", "Fermer");
    ("Cancel", "Annuler");
    ("Delete", "Supprimer");
    ("Rename", "Renommer");
    ("Show", "Afficher");
    ("Menu", "Menu");
    ("Settings", "Réglages");
    ("Credits", "Crédits");
    ("Offline maps", "Cartes hors ligne");
    ("Favourite places", "Lieux favoris");
    ("GPX traces", "Traces GPX");
    ("Reload to update", "Recharger pour mettre à jour");
    ("Reload", "Recharger");
    ("Later", "Plus tard");
    ("New version of the app", "Nouvelle version de l'application");
    ("New map version", "Nouvelle version de la carte");
    ("The map could not start", "La carte n'a pas pu démarrer");
    ( "The map display was interrupted",
      "L'affichage de la carte a été interrompu" );
    ("Text size on the map", "Taille du texte sur la carte");
    ("Small", "Petit");
    ("Normal", "Normal");
    ("Large", "Grand");
    ("Largest", "Très grand");
    ("For developers", "Pour les développeurs");
    ("Debug display", "Informations de débogage");
    ("Map", "Carte");
    ("Terrain", "Relief");
    ( "© OpenStreetMap contributors, under the Open Database License.",
      "© les contributeurs d'OpenStreetMap, sous licence Open Database License."
    );
    ( "Relief, contour lines and heights from Mapterhorn, built from open \
       elevation data.",
      "Relief, courbes de niveau et altitudes de Mapterhorn, à partir de \
       données d'altitude ouvertes." );
    ("Mapterhorn and its sources", "Mapterhorn et ses sources");
    ("Zoom in", "Zoom avant");
    ("Back to north", "Revenir au nord");
    ( "Back to north (drag with the right button to turn the map)",
      "Revenir au nord (glisser avec le bouton droit pour tourner la carte)" );
    ("Zoom out", "Zoom arrière");
    ("Fullscreen", "Plein écran");
    ("Exit fullscreen", "Quitter le plein écran");
    ("Layers & map style", "Couches et style de carte");
    ("Map style", "Style de carte");
    ("Auto", "Auto");
    ("General", "Général");
    ("Outdoor", "Randonnée");
    ("Cycling", "Vélo");
    ("Dark", "Sombre");
    ("Display", "Affichage");
    ("Cycle routes", "Itinéraires cyclables");
    ("Hiking routes", "Itinéraires de randonnée");
    ("Metro and tram lines", "Lignes de métro et de tram");
    ("Terrain relief", "Relief");
    ("3D buildings", "Bâtiments en 3D");
    ("3D view", "Vue en 3D");
    ( "Metro lines could not be loaded",
      "Impossible de charger les lignes de métro" );
    ("Show more or less", "Agrandir ou réduire");
    ("Car", "Voiture");
    ("Bike", "Vélo");
    ("Foot", "À pied");
    ("car", "en voiture");
    ("bike", "à vélo");
    ("foot", "à pied");
    ("Route by bike", "Itinéraire à vélo");
    ("Fast", "Rapide");
    ("Balanced", "Équilibré");
    ("Safe", "Sûr");
    ("The shortest time", "Le trajet le plus rapide");
    ( "Quieter roads and cycle paths when they are not much longer",
      "Rues calmes et pistes cyclables si le détour reste modéré" );
    ( "Quiet roads and cycle paths, even if they are longer",
      "Rues calmes et pistes cyclables, même avec un détour" );
    ("Directions", "Itinéraire");
    ("Close directions", "Fermer l'itinéraire");
    ("Use current location", "Utiliser ma position");
    ("Clear destination", "Effacer la destination");
    ("Move earlier", "Avancer d'un rang");
    ("Remove stop", "Retirer l'étape");
    ("Reverse the route", "Inverser l'itinéraire");
    ("Live GPS", "GPS en direct");
    ("Fit route", "Voir tout");
    ("Clear", "Effacer");
    ("Save GPX", "Exporter en GPX");
    ("Route %s", "Itinéraire %s");
    ("Tap map to set origin…", "Touchez la carte pour choisir le départ…");
    ("Current location", "Ma position");
    ("Current location (locating…)", "Ma position (recherche…)");
    ("Current location (tap to pick)", "Ma position (toucher pour choisir)");
    ("Choose starting point", "Choisir le départ");
    ("Tap map to set destination…", "Touchez la carte pour choisir l'arrivée…");
    ("Choose destination", "Choisir l'arrivée");
    ("Tap map to move this stop…", "Touchez la carte pour déplacer l'étape…");
    ("Tap map to add a stop…", "Touchez la carte pour ajouter une étape…");
    ("+ Add stop", "+ Ajouter une étape");
    ("Calculating route…", "Calcul de l'itinéraire…");
    ("the start", "le départ");
    ("the destination", "l'arrivée");
    ("stop %s", "l'étape %s");
    ("%s and %s", "%s et %s");
    ("these points", "ces points");
    ("No %s route found between %s", "Aucun itinéraire %s entre %s");
    ("Could not compute route", "Impossible de calculer l'itinéraire");
    ( "Tap anywhere on the map to set destination",
      "Touchez la carte pour choisir l'arrivée" );
    ( "Waiting for GPS… or tap map to set origin",
      "En attente du GPS… ou touchez la carte pour choisir le départ" );
    ( "Tap anywhere on the map to set origin",
      "Touchez la carte pour choisir le départ" );
    ("Arrive %s", "Arrivée %s");
    ("Dropped pin", "Repère");
    ("Shared place", "Lieu partagé");
    ("Waypoint", "Point de la trace");
    ("Favourite", "Favori");
    ("Location", "Position");
    ("Copy coords", "Copier les coordonnées");
    ("Share", "Partager");
    ("From here", "Partir d'ici");
    ("Add stop", "Ajouter une étape");
    ("★ Saved", "★ Enregistré");
    ("☆ Save", "☆ Enregistrer");
    ( "The browser refused to store the place",
      "Le navigateur a refusé d'enregistrer le lieu" );
    ("Removed from favourites", "Retiré des favoris");
    ("Saved to favourites", "Ajouté aux favoris");
    ("Name of the place", "Nom du lieu");
    ("Coordinates copied", "Coordonnées copiées");
    ("Link copied", "Lien copié");
    ("Cannot copy the link", "Impossible de copier le lien");
    ("Unnamed route", "Itinéraire sans nom");
    ("hiking route", "itinéraire de randonnée");
    ("international hiking route", "itinéraire de randonnée international");
    ("national hiking route", "itinéraire de randonnée national");
    ("regional hiking route", "itinéraire de randonnée régional");
    ("local hiking route", "itinéraire de randonnée local");
    ("cycle route", "itinéraire cyclable");
    ("international cycle route", "itinéraire cyclable international");
    ("national cycle route", "itinéraire cyclable national");
    ("regional cycle route", "itinéraire cyclable régional");
    ("local cycle route", "itinéraire cyclable local");
    ( "No favourite places yet. Tap a place on the map, then Save.",
      "Aucun lieu favori. Touchez un lieu sur la carte, puis Enregistrer." );
    ("City", "Grande ville");
    ("Town", "Ville");
    ("Village", "Village");
    ("District", "Quartier");
    ("Station", "Gare");
    ("Hamlet", "Hameau");
    ("Neighbourhood", "Quartier");
    ("Coordinates", "Coordonnées");
    ("No place found", "Aucun lieu trouvé");
    ( "The list of places could not be loaded",
      "Impossible de charger la liste des lieux" );
    ("Loading…", "Chargement…");
    ("Search a place", "Chercher un lieu");
    ("Search a town, a station…", "Une ville, une gare…");
    ("Following location (%s)", "Position suivie (%s)");
    ("Recenter on location (%s)", "Recentrer sur la position (%s)");
    ("Locating…", "Recherche de la position…");
    ("Center on current location", "Centrer sur ma position");
    ("Geolocation is not supported", "La géolocalisation n'est pas disponible");
    ("Location permission denied", "Accès à la position refusé");
    ("Location unavailable", "Position indisponible");
    ("Location timed out", "Position introuvable à temps");
    ("Unable to determine location", "Impossible de déterminer la position");
    ("Elevation along the way", "Altitude le long du parcours");
    ("Elevation %s to %s m", "Altitude de %s à %s m");
    ( "Elevation is known for part of the way only. Show it whole to load the \
       rest.",
      "L'altitude n'est connue que sur une partie du parcours. Affichez-le en \
       entier pour charger le reste." );
    ("height unknown", "altitude inconnue");
    ("flat", "plat");
    ("slope %s%%", "pente %s %%");
    ("Climbs", "Montées");
    ("%s%%", "%s %%");
    ( "This browser cannot keep the trace: it will be gone after a reload",
      "Ce navigateur ne peut pas garder la trace : elle disparaîtra au \
       rechargement" );
    ( "No traces yet. A GPX file can also be dropped on the map.",
      "Aucune trace. Vous pouvez aussi déposer un fichier GPX sur la carte." );
    ("Change the colour", "Changer la couleur");
    ("Delete this trace?", "Supprimer cette trace ?");
    ("On the map", "Sur la carte");
    ("Name of the trace", "Nom de la trace");
    ("Fit", "Voir tout");
    ("Hide", "Masquer");
    ("All traces", "Mes traces");
    ("Open GPX files…", "Ouvrir des fichiers GPX…");
    ("Cannot open these files", "Impossible d'ouvrir ces fichiers");
    ("Opening…", "Ouverture…");
    ("%s traces added", "%s traces ajoutées");
    ("%s waypoint", "%s point");
    ("%s waypoints", "%s points");
    ("%s days", "%s jours");
    ("Clear cache", "Vider le cache");
    ("Cancel download", "Annuler le téléchargement");
    ("Do not suggest again", "Ne plus proposer");
    ("Search a region", "Chercher une région");
    ("Search a region…", "Chercher une région…");
    ("Download", "Télécharger");
    ("Download %s", "Télécharger %s");
    ("Saved: %s MB · Cache: %s MB", "Enregistré : %s Mo · Cache : %s Mo");
    ("%s MB", "%s Mo");
    ("Downloaded", "Téléchargées");
    ("In view", "À l'écran");
    ("Elsewhere", "Ailleurs");
    ("No region of this name.", "Aucune région de ce nom.");
    ( "No named regions available for this map.",
      "Aucune région disponible pour cette carte." );
    ( "Nothing to download here. Move the map to the area you want, or search \
       for it below.",
      "Rien à télécharger ici. Déplacez la carte vers la zone voulue, ou \
       cherchez-la ci-dessous." );
    ("Country", "Pays");
    ("Region", "Région");
    ("Department", "Département");
    ("Level %s", "Niveau %s");
    ("Saved ✓", "Enregistrée ✓");
    ("Update available", "Mise à jour disponible");
    ("%s MB to download", "%s Mo à télécharger");
    ("Update", "Mettre à jour");
    ("Preparing the update…", "Préparation de la mise à jour…");
    ("Updating · %s / %s MB", "Mise à jour · %s / %s Mo");
    ("Update automatically", "Mettre à jour automatiquement");
    ("Up to %s MB", "Jusqu'à %s Mo");
    ( "Large updates over mobile data",
      "Grosses mises à jour sur le réseau mobile" );
    ("Up to %s MB instead of %s", "Jusqu'à %s Mo au lieu de %s");
    ("Downloaded maps updated", "Cartes hors ligne mises à jour");
    ("%s: update available", "%s : mise à jour disponible");
    ( "No connection: this area is in your downloaded maps",
      "Pas de connexion : cette zone est dans vos cartes hors ligne" );
    ("Preparing %s…", "Préparation : %s…");
    ("Downloading %s · %s / %s MB", "Téléchargement : %s · %s / %s Mo");
    ("%s saved for offline use", "%s : carte disponible hors ligne");
    ("%s removed", "%s : carte supprimée");
    ("Download cancelled", "Téléchargement annulé");
    ("Download failed: %s", "Échec du téléchargement : %s");
    ("Offline maps are in the menu", "Les cartes hors ligne sont dans le menu");
    ("Browsing cache cleared", "Cache vidé");
    ("%s: downloaded", "%s : téléchargée");
    ("%s: not downloaded", "%s : non téléchargée");
  ]

(* The kinds of place, after the classes of the labels of the map. *)
let kinds =
  [
    ("country", "pays");
    ("ocean", "océan");
    ("state", "région");
    ("sea", "mer");
    ("city", "grande ville");
    ("town", "ville");
    ("village", "village");
    ("mountain range", "massif");
    ("suburb", "quartier");
    ("island", "île");
    ("bay", "baie");
    ("hamlet", "hameau");
    ("landform", "relief");
    ("neighbourhood", "quartier");
    ("square", "place");
    ("locality", "lieu-dit");
    ("continent", "continent");
    ("motorway junction", "sortie d'autoroute");
    ("housenumber", "adresse");
    ("major", "voie rapide");
    ("primary", "route principale");
    ("secondary", "route secondaire");
    ("tertiary", "route");
    ("minor", "rue");
    ("track", "chemin");
    ("path", "sentier");
    ("river", "rivière");
    ("stream", "ruisseau");
    ("water", "plan d'eau");
    ("protected area", "zone protégée");
    ("glacier", "glacier");
    ("park", "parc");
    ("pedestrian area", "zone piétonne");
    ("beach", "plage");
    ("pier", "jetée");
    ("landuse", "zone");
    ("building", "bâtiment");
    ("ref motorway", "autoroute");
    ("ref trunk", "voie rapide");
    ("ref primary", "route principale");
    ("ref secondary", "route secondaire");
    ("rail station", "gare");
    ("airport", "aéroport");
    ("hospital", "hôpital");
    ("university", "université");
    ("museum", "musée");
    ("castle", "château");
    ("major place of worship", "lieu de culte");
    ("major theatre", "théâtre");
    ("major library", "bibliothèque");
    ("major gallery", "galerie");
    ("major manor", "manoir");
    ("major tower", "tour");
    ("major memorial", "mémorial");
    ("attraction", "attraction");
    ("stadium", "stade");
    ("peak", "sommet");
    ("viewpoint", "point de vue");
    ("townhall", "mairie");
    ("monument", "monument");
    ("volcano", "volcan");
    ("lighthouse", "phare");
    ("ruins", "ruines");
    ("archaeological site", "site archéologique");
    ("zoo", "zoo");
    ("aquarium", "aquarium");
    ("theme park", "parc d'attractions");
    ("observatory", "observatoire");
    ("marina", "port de plaisance");
    ("aerialway station", "station de remontée mécanique");
    ("subway station", "station de métro");
    ("tram stop", "arrêt de tram");
    ("bus station", "gare routière");
    ("ferry", "ferry");
    ("theatre", "théâtre");
    ("cinema", "cinéma");
    ("library", "bibliothèque");
    ("place of worship", "lieu de culte");
    ("gallery", "galerie");
    ("manor", "manoir");
    ("tower", "tour");
    ("school", "école");
    ("pharmacy", "pharmacie");
    ("clinic", "clinique");
    ("police", "police");
    ("fire station", "caserne de pompiers");
    ("post office", "bureau de poste");
    ("supermarket", "supermarché");
    ("hotel", "hôtel");
    ("sports centre", "centre sportif");
    ("civic", "bâtiment public");
    ("subway entrance", "entrée de métro");
    ("memorial", "mémorial");
    ("fuel", "station-service");
    ("bicycle shop", "magasin de vélos");
    ("bicycle repair", "réparation de vélos");
    ("alpine hut", "refuge");
    ("camp site", "camping");
    ("parking", "parking");
    ("information", "information");
    ("saddle", "col");
    ("waterfall", "cascade");
    ("spring", "source");
    ("ford", "gué");
    ("cave", "grotte");
    ("shelter", "abri");
    ("worship christian", "église");
    ("worship muslim", "mosquée");
    ("worship jewish", "synagogue");
    ("worship buddhist", "temple bouddhiste");
    ("water tower", "château d'eau");
    ("windmill", "moulin à vent");
    ("watermill", "moulin à eau");
    ("golf", "golf");
    ("swimming", "piscine");
    ("courthouse", "tribunal");
    ("embassy", "ambassade");
    ("prison", "prison");
    ("wayside cross", "calvaire");
    ("caravan site", "aire de camping-cars");
    ("hot spring", "source chaude");
    ("slipway", "cale de mise à l'eau");
    ("restaurant", "restaurant");
    ("cafe", "café");
    ("ice cream", "glacier (glaces)");
    ("fast food", "restauration rapide");
    ("bar", "bar");
    ("pub", "pub");
    ("nightclub", "boîte de nuit");
    ("bakery", "boulangerie");
    ("convenience", "épicerie");
    ("butcher", "boucherie");
    ("greengrocer", "primeur");
    ("alcohol shop", "caviste");
    ("confectionery", "confiserie");
    ("seafood", "poissonnerie");
    ("food shop", "alimentation");
    ("bookshop", "librairie");
    ("outdoor shop", "magasin de plein air");
    ("sports shop", "magasin de sport");
    ("clothes", "vêtements");
    ("hardware", "quincaillerie");
    ("hairdresser", "coiffeur");
    ("florist", "fleuriste");
    ("optician", "opticien");
    ("laundry", "laverie");
    ("gift", "cadeaux");
    ("bank", "banque");
    ("atm", "distributeur de billets");
    ("doctor", "médecin");
    ("dentist", "dentiste");
    ("veterinary", "vétérinaire");
    ("bus stop", "arrêt de bus");
    ("toilets", "toilettes");
    ("drinking water", "eau potable");
    ("kindergarten", "école maternelle");
    ("bicycle rental", "location de vélos");
    ("bicycle parking", "parking à vélos");
    ("car rental", "location de voitures");
    ("taxi", "taxi");
    ("car repair", "garage");
    ("charging station", "borne de recharge");
    ("holiday rental", "location de vacances");
    ("fitness", "salle de sport");
    ("artwork", "œuvre d'art");
    ("picnic site", "aire de pique-nique");
    ("bbq", "barbecue");
    ("campfire", "foyer");
    ("playground", "aire de jeux");
    ("fountain", "fontaine");
    ("guidepost", "poteau indicateur");
    ("info board", "panneau d'information");
    ("cairn", "cairn");
    ("hunting stand", "affût de chasse");
    ("post box", "boîte aux lettres");
    ("recycling", "recyclage");
    ("power tower", "pylône");
    ("barrier lift gate", "barrière levante");
    ("barrier stile", "échalier");
    ("barrier cycle", "chicane");
    ("barrier cattle grid", "passage canadien");
    ("barrier gate", "portail");
    ("barrier bollard", "borne");
    ("tree", "arbre");
  ]

let french =
  Js.to_bool
    (Js.Unsafe.js_expr
       "(function () { try { var l = new \
        URLSearchParams(location.search).get('lang') || navigator.language || \
        ''; return /^fr\\b/i.test(l); } catch (e) { return false; } })()")

module Table = Hashtbl.Make (struct
  type t = string

  let equal = String.equal
  let hash = String.hash
end)

let table =
  lazy
    (let t = Table.create 512 in
     List.iter (fun (k, v) -> Table.replace t k v) (texts @ kinds);
     t)

let s text =
  if french then
    Option.value (Table.find_opt (Lazy.force table) text) ~default:text
  else text

(* [%s]: the next value; [%%]: a percent sign. *)
let f text values =
  let text = s text in
  let b = Buffer.create 80 and n = String.length text in
  let rec go i values =
    if i < n then
      match (text.[i], values) with
      | '%', v :: rest when i + 1 < n && Char.equal text.[i + 1] 's' ->
          Buffer.add_string b v;
          go (i + 2) rest
      | '%', _ when i + 1 < n && Char.equal text.[i + 1] '%' ->
          Buffer.add_char b '%';
          go (i + 2) values
      | c, _ ->
          Buffer.add_char b c;
          go (i + 1) values
  in
  go 0 values;
  Buffer.contents b

let num text =
  if french then String.map (function '.' -> ',' | c -> c) text else text

let init () =
  Dom_html.document##.documentElement##setAttribute
    (Js.string "lang")
    (Js.string (if french then "fr" else "en"))
