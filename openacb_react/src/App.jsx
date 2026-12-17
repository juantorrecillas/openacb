import { lazy, Suspense, useCallback, useEffect, useMemo, useRef, useState } from 'react'
import { Routes, Route, useLocation, Link, Navigate } from 'react-router-dom'
import { Analytics } from '@vercel/analytics/react'
import SiteHeader from './components/SiteHeader'
import { getPageMetadata, updatePageMetadata } from './seo/metadata.js'
import { getPrerenderedPage } from './seo/prerender.js'
import { trackEvent, trackPageview } from './utils/analytics.js'
import { BarChart3, Target, Users, TrendingUp, Percent, Trophy, Info, UserCircle, GitCompareArrows, Fingerprint, Activity, Crown, Flame, Scale, Sparkles, Mail } from 'lucide-react'
import {
  ROUTE_MANIFEST,
  buildAboutPath,
  buildContactPath,
  buildFourFactorsPath,
  buildGamesPath,
  buildLineupAnalysisPath,
  buildLineupRankingsPath,
  buildPlayerClutchPath,
  buildPlayerComparisonPath,
  buildPlayerProfilePath,
  buildPlayerSimilarityPath,
  buildPlayerStatsPath,
  buildShotChartsPath,
  buildTeamComparisonPath,
  buildTeamClutchPath,
  buildTeamProfilePath,
  buildTeamQuartersPath,
  buildTeamStatsPath,
  buildZoneLeadersPath,
  canonicalizePathname,
  matchCanonicalRoute,
  matchLegacyRoute,
  resolveCanonicalEntityLocation,
  resolveLegacyLocation,
} from './routing'
import { addPlayerNames, buildProfileSlugs } from './utils/profileSlugs.js'
// Each tool's code is fetched by tab id, so it can start downloading while the tool's data loads.
const PAGE_LOADERS = {
  home: () => import('./pages/Home'),
  about: () => import('./pages/About'),
  contact: () => import('./pages/Contact'),
  teams: () => import('./pages/TeamStats'),
  fingerprint: () => import('./pages/TeamFingerprint'),
  matchup: () => import('./pages/TeamMatchup'),
  gameflow: () => import('./pages/GameFlow'),
  teamClutch: () => import('./pages/GameFlow'),
  quarters: () => import('./pages/TeamPace'),
  factors: () => import('./pages/FourFactors'),
  players: () => import('./pages/PlayerStats'),
  profile: () => import('./pages/PlayerProfile'),
  similarity: () => import('./pages/PlayerSimilarity'),
  comparison: () => import('./pages/PlayerComparison'),
  clutch: () => import('./pages/ClutchStats'),
  lineups: () => import('./pages/LineupAnalysis'),
  rankings: () => import('./pages/LineupRankings'),
  shots: () => import('./pages/ShotCharts'),
  zoneleaders: () => import('./pages/ZoneLeaders'),
}

const Home = lazy(PAGE_LOADERS.home)
const ShotCharts = lazy(PAGE_LOADERS.shots)
const TeamStats = lazy(PAGE_LOADERS.teams)
const PlayerStats = lazy(PAGE_LOADERS.players)
const LineupAnalysis = lazy(PAGE_LOADERS.lineups)
const LineupRankings = lazy(PAGE_LOADERS.rankings)
const FourFactors = lazy(PAGE_LOADERS.factors)
const PlayerProfile = lazy(PAGE_LOADERS.profile)
const About = lazy(PAGE_LOADERS.about)
const Contact = lazy(PAGE_LOADERS.contact)
const PlayerSimilarity = lazy(PAGE_LOADERS.similarity)
const PlayerComparison = lazy(PAGE_LOADERS.comparison)
const TeamFingerprint = lazy(PAGE_LOADERS.fingerprint)
const TeamMatchup = lazy(PAGE_LOADERS.matchup)
const GameFlow = lazy(PAGE_LOADERS.gameflow)
const TeamClutchPage = lazy(() => PAGE_LOADERS.teamClutch().then(module => ({ default: module.TeamClutchPage })))
const TeamPace = lazy(PAGE_LOADERS.quarters)
const ZoneLeaders = lazy(PAGE_LOADERS.zoneleaders)
const ClutchStats = lazy(PAGE_LOADERS.clutch)

const DATA_RESOURCES = {
  teams: { url: '/data/teams.json' },
  teamsByStage: { url: '/data/teams-by-stage.json' },
  players: { url: '/data/players.json' },
  playersByStage: { url: '/data/players-by-stage.json' },
  // ids, names, team and position only (built by scripts/build-light-data.mjs)
  playerIndex: { url: '/data/player-index.json' },
  playerNames: { url: '/data/player-names.json', fallback: {} },
  similarity: { url: '/data/similarity.json' },
  teamLogos: { url: '/data/team-logos.json', fallback: {} },
  playerPhotos: { url: '/data/player-photos.json', fallback: {} },
  playerBio: { url: '/data/player-bio.json', fallback: {} },
  teamIdentities: { url: '/data/team-identities.json' },
}

const DATA_REQUIREMENTS = {
  home: [],
  about: [],
  contact: [],
  teams: ['teamsByStage', 'teamLogos'],
  fingerprint: ['teams', 'players', 'playerIndex', 'playerNames', 'playerBio', 'teamLogos'],
  matchup: ['teams', 'teamLogos'],
  gameflow: ['teams', 'playerIndex', 'playerNames'],
  quarters: ['teams'],
  teamClutch: ['teams'],
  factors: ['teams'],
  players: ['playersByStage', 'playerIndex', 'playerNames', 'playerBio'],
  profile: ['players', 'playersByStage', 'playerIndex', 'playerNames', 'playerPhotos', 'playerBio'],
  similarity: ['players', 'playerIndex', 'playerNames', 'similarity'],
  comparison: ['players', 'playerIndex', 'playerNames', 'playerPhotos', 'playerBio'],
  clutch: ['teams', 'playerIndex', 'playerNames', 'playerBio'],
  lineups: ['teams', 'playerIndex', 'playerNames', 'playerPhotos'],
  rankings: ['teams', 'playerIndex', 'playerNames'],
  shots: ['teams', 'playerIndex', 'playerNames', 'playerPhotos'],
  zoneleaders: ['teams', 'playerIndex', 'playerNames', 'playerPhotos'],
}

const INITIAL_DATA = Object.fromEntries(Object.keys(DATA_RESOURCES).map(key => [key, null]))

const TAB_PATHS = {
  home: '/',
  teams: buildTeamStatsPath(),
  fingerprint: buildTeamProfilePath(),
  matchup: buildTeamComparisonPath(),
  gameflow: buildGamesPath(),
  factors: buildFourFactorsPath(),
  players: buildPlayerStatsPath(),
  profile: buildPlayerProfilePath(),
  similarity: buildPlayerSimilarityPath(),
  comparison: buildPlayerComparisonPath(),
  clutch: buildPlayerClutchPath(),
  lineups: buildLineupAnalysisPath(),
  rankings: buildLineupRankingsPath(),
  shots: buildShotChartsPath(),
  zoneleaders: buildZoneLeadersPath(),
  about: buildAboutPath(),
  contact: buildContactPath(),
}

// navigation structure: single tabs and grouped dropdowns
const NAV = [
  {
    id: 'equipos', label: 'Equipos', short: 'Equipos', icon: BarChart3,
    tabs: [
      { id: 'teams',       label: 'Estadísticas de Equipo', icon: BarChart3 },
      { id: 'fingerprint', label: 'Perfil de Equipo',       icon: Fingerprint },
      { id: 'gameflow',    label: 'Análisis de Partido',    icon: Activity },
      { id: 'factors',     label: 'Four Factors',           icon: Percent },
    ],
  },
  {
    id: 'jugadores', label: 'Jugadores', short: 'Jugadores', icon: Users,
    tabs: [
      { id: 'players', label: 'Estadísticas de Jugador', icon: Users },
      { id: 'profile', label: 'Perfil de Jugador',       icon: UserCircle },
      { id: 'clutch',  label: 'Estadísticas Clutch',     icon: Flame },
    ],
  },
  {
    id: 'herramientas', label: 'Comparativas', short: 'Comparativas', icon: Sparkles,
    tabs: [
      { id: 'similarity', label: 'Similitud',          icon: Sparkles },
      { id: 'comparison', label: 'Comparar Jugadores', icon: GitCompareArrows },
      { id: 'matchup',    label: 'Cara a Cara',        icon: Scale },
    ],
  },
  {
    id: 'alineaciones', label: 'Alineaciones', short: 'Alineaciones', icon: TrendingUp,
    tabs: [
      { id: 'lineups',  label: 'Análisis On/Off',      icon: TrendingUp },
      { id: 'rankings', label: 'Mejores Alineaciones', icon: Trophy },
    ],
  },
  {
    id: 'tiro', label: 'Tiro', short: 'Tiro', icon: Target,
    tabs: [
      { id: 'shots',       label: 'Cartas de Tiro',   icon: Target },
      { id: 'zoneleaders', label: 'Líderes por Zona', icon: Crown },
    ],
  },
  { id: 'about', label: 'Proyecto', short: 'Proyecto', icon: Info, single: true },
  { id: 'contact', label: 'Contacto', short: 'Contacto', icon: Mail, single: true },
]

// return the group id that contains the given tab id
function getActiveGroup(tabId) {
  for (const item of NAV) {
    if (item.single && item.id === tabId) return item.id
    if (item.tabs && item.tabs.some(t => t.id === tabId)) return item.id
  }
  return null
}

// The prerendered summary of an entity page, shown until the tool can render.
function PrerenderedContent({ html, status }) {
  return (
    <div className="prerender-live">
      <p className="prerender-loading" role="status" aria-live="polite">{status}</p>
      <div className="prerender-content" dangerouslySetInnerHTML={{ __html: html }} />
    </div>
  )
}

function RouteProblem({ title, message }) {
  return (
    <div className="mx-auto my-16 max-w-lg rounded-lg border border-acb-200 bg-white p-6 text-center shadow-sm" role="alert">
      <h1 className="text-xl font-semibold text-acb-900">{title}</h1>
      <p className="mt-2 text-sm text-acb-600">{message}</p>
      <Link to="/" className="mt-5 inline-flex rounded-lg bg-acb-900 px-4 py-2 text-sm font-medium text-white hover:bg-acb-800">
        Volver al inicio
      </Link>
    </div>
  )
}

function LegacyRedirect({ context }) {
  const location = useLocation()
  const resolution = resolveLegacyLocation(location, context)

  if (resolution?.status === 'redirect') return <Navigate to={resolution.to} replace />
  if (resolution?.status === 'needs-data') {
    return <div className="py-16 text-center text-acb-500" role="status">Cargando enlace...</div>
  }
  if (resolution?.status === 'ambiguous') {
    return (
      <RouteProblem
        title="El enlace necesita más información"
        message="Hay más de una entidad que coincide con este enlace antiguo. Abre la herramienta y selecciona la opción correcta."
      />
    )
  }
  return <RouteProblem title="Enlace no encontrado" message="La entidad indicada en este enlace no existe o ya no está disponible." />
}

function App() {
  const location = useLocation()
  const normalizedPathname = canonicalizePathname(location.pathname).toLocaleLowerCase('es')
  const canonicalMatch = matchCanonicalRoute(normalizedPathname)
  const legacyMatch = canonicalMatch ? null : matchLegacyRoute(normalizedPathname)
  const routeMatch = canonicalMatch || legacyMatch
  const pathNeedsNormalization = Boolean(routeMatch && normalizedPathname !== location.pathname)
  const activeTab = routeMatch?.route.tabId || null

  const [data, setData] = useState(INITIAL_DATA)
  const [loadError, setLoadError] = useState('')
  const [retryToken, setRetryToken] = useState(0)
  const dataRequestsRef = useRef({})

  useEffect(() => {
    window.scrollTo({ top: 0, left: 0 })
  }, [location.pathname])

  // One page view per path (filter changes only touch the query string), and
  // one "herramienta" event each time the visitor opens a different tool.
  // Old URLs redirect straight away, so only their destination is counted.
  const routeId = routeMatch?.route.id || null
  const isLegacyPath = Boolean(legacyMatch)
  useEffect(() => {
    if (!isLegacyPath) trackPageview()
  }, [normalizedPathname, isLegacyPath])
  useEffect(() => {
    if (routeId) trackEvent('herramienta', { id: routeId })
  }, [routeId])

  // Fetch the tool's code now instead of after its data; lazy() reuses the same module.
  useEffect(() => {
    PAGE_LOADERS[activeTab]?.().catch(() => {})
  }, [activeTab])

  const [shotsCache, setShotsCache] = useState({})
  const [loadingShots, setLoadingShots] = useState({})
  const [lineupsCache, setLineupsCache] = useState({})
  const [loadingLineups, setLoadingLineups] = useState({})
  const [gameFlowCache, setGameFlowCache] = useState({})
  const [loadingGameFlow, setLoadingGameFlow] = useState({})
  const [teamPaceCache, setTeamPaceCache] = useState({})
  const [loadingTeamPace, setLoadingTeamPace] = useState({})
  const [clutchCache, setClutchCache] = useState({})
  const [loadingClutch, setLoadingClutch] = useState({})
  const [onOffCache, setOnOffCache] = useState({})
  const [loadingOnOff, setLoadingOnOff] = useState({})
  const onOffRequestsRef = useRef({})

  const legacyNeedsTeamIdentities = Boolean(
    legacyMatch
    && ['team', 'teamA', 'teamB'].some(param => legacyMatch.params[param])
  )
  const requiredResources = legacyNeedsTeamIdentities
    ? [...(DATA_REQUIREMENTS[activeTab] || []), 'teamIdentities']
    : (DATA_REQUIREMENTS[activeTab] || [])
  const missingResources = requiredResources.filter(key => data[key] == null)
  const missingKey = missingResources.join('|')

  useEffect(() => {
    if (!missingKey) {
      setLoadError('')
      return
    }

    setLoadError('')
    const loadResource = (key) => {
      if (dataRequestsRef.current[key]) return dataRequestsRef.current[key]

      const resource = DATA_RESOURCES[key]
      const request = fetch(resource.url)
        .then(async response => {
          if (!response.ok) {
            if (Object.hasOwn(resource, 'fallback')) return resource.fallback
            throw new Error(`No se pudo cargar ${resource.url}`)
          }
          return response.json()
        })
        .then(value => {
          setData(previous => previous[key] == null ? { ...previous, [key]: value } : previous)
          return value
        })
        .finally(() => {
          delete dataRequestsRef.current[key]
        })

      dataRequestsRef.current[key] = request
      return request
    }

    Promise.all(missingKey.split('|').map(loadResource)).catch(error => {
      console.error('Error cargando datos:', error)
      setLoadError('No se han podido cargar los datos. Comprueba la conexión e inténtalo de nuevo.')
    })
  }, [missingKey, retryToken])

  // The index has one row per player, season and team (same rows as players.json),
  // so every tool gets the same profile slugs whichever big file it loaded.
  const playerProfileSlugs = useMemo(
    () => buildProfileSlugs(data.playerIndex || [], data.playerNames || {}),
    [data.playerIndex, data.playerNames],
  )
  const namedPlayerIndex = useMemo(
    () => addPlayerNames(data.playerIndex, data.playerNames || {}, playerProfileSlugs),
    [data.playerIndex, data.playerNames, playerProfileSlugs],
  )
  const namedPlayers = useMemo(
    () => addPlayerNames(data.players, data.playerNames || {}, playerProfileSlugs),
    [data.players, data.playerNames, playerProfileSlugs],
  )
  const namedPlayersByStage = useMemo(
    () => addPlayerNames(data.playersByStage, data.playerNames || {}, playerProfileSlugs),
    [data.playersByStage, data.playerNames, playerProfileSlugs],
  )

  const requestedGameSeason = canonicalMatch?.routeId === 'games'
    ? Number(new URLSearchParams(location.search).get('temporada'))
    : null
  const routeGames = Number.isInteger(requestedGameSeason)
    && Object.hasOwn(gameFlowCache, requestedGameSeason)
    ? gameFlowCache[requestedGameSeason]
    : undefined
  const routingContext = useMemo(() => ({
    players: namedPlayerIndex,
    teamIdentities: data.teamIdentities,
    teamRows: data.teams,
    ...(routeGames !== undefined ? { games: routeGames } : {}),
  }), [data.teamIdentities, data.teams, namedPlayerIndex, routeGames])
  // Memoized: it scans every player row, and App re-renders each time a season file arrives.
  const hasCanonicalMatch = Boolean(canonicalMatch)
  const canonicalResolution = useMemo(
    () => (hasCanonicalMatch ? resolveCanonicalEntityLocation(location, routingContext) : null),
    [hasCanonicalMatch, location, routingContext],
  )

  const entityNotFound = ['not-found', 'ambiguous'].includes(canonicalResolution?.status)
  // On the prerendered page the server's entity title, description and image
  // stay in place (crawlers that run JS read them after the app starts).
  const prerenderedPage = getPrerenderedPage()
  const onPrerenderedPage = Boolean(prerenderedPage && prerenderedPage.path === normalizedPathname)
  useEffect(() => {
    updatePageMetadata(onPrerenderedPage && !entityNotFound
      ? prerenderedPage.metadata
      : getPageMetadata(location.pathname, { notFound: entityNotFound }))
  }, [location.pathname, entityNotFound, onPrerenderedPage, prerenderedPage])

  const loadShotsForSeason = useCallback(async (season) => {
    if (shotsCache[season]) return shotsCache[season]
    if (loadingShots[season]) return []
    try {
      setLoadingShots(prev => ({ ...prev, [season]: true }))
      const response = await fetch(`/data/shots-${season}.json`)
      if (!response.ok) throw new Error('Shot data not found')
      const shots = await response.json()
      setShotsCache(prev => ({ ...prev, [season]: shots }))
      setLoadingShots(prev => ({ ...prev, [season]: false }))
      return shots
    } catch (error) {
      console.error(`Error loading shots for season ${season}:`, error)
      setShotsCache(prev => ({ ...prev, [season]: [] }))
      setLoadingShots(prev => ({ ...prev, [season]: false }))
      return []
    }
  }, [shotsCache, loadingShots])

  const loadLineupsForSeason = useCallback(async (season) => {
    if (lineupsCache[season]) return lineupsCache[season]
    if (loadingLineups[season]) return null
    try {
      setLoadingLineups(prev => ({ ...prev, [season]: true }))
      const response = await fetch(`/data/lineups-${season}.json`)
      if (!response.ok) throw new Error('Lineup data not found')
      const lineupData = await response.json()
      setLineupsCache(prev => ({ ...prev, [season]: lineupData }))
      setLoadingLineups(prev => ({ ...prev, [season]: false }))
      return lineupData
    } catch (error) {
      console.error(`Error loading lineups for season ${season}:`, error)
      setLineupsCache(prev => ({ ...prev, [season]: {} }))
      setLoadingLineups(prev => ({ ...prev, [season]: false }))
      return null
    }
  }, [lineupsCache, loadingLineups])

  const loadGameFlowForSeason = useCallback(async (season) => {
    if (gameFlowCache[season]) return gameFlowCache[season]
    if (loadingGameFlow[season]) return []
    try {
      setLoadingGameFlow(prev => ({ ...prev, [season]: true }))
      const response = await fetch(`/data/gameflow-${season}.json`)
      if (!response.ok) throw new Error('Game flow data not found')
      const gameFlowData = await response.json()
      setGameFlowCache(prev => ({ ...prev, [season]: gameFlowData }))
      setLoadingGameFlow(prev => ({ ...prev, [season]: false }))
      return gameFlowData
    } catch (error) {
      console.error(`Error loading game flow for season ${season}:`, error)
      setGameFlowCache(prev => ({ ...prev, [season]: [] }))
      setLoadingGameFlow(prev => ({ ...prev, [season]: false }))
      return []
    }
  }, [gameFlowCache, loadingGameFlow])

  const loadTeamPaceForSeason = useCallback(async (season) => {
    if (teamPaceCache[season]) return teamPaceCache[season]
    if (loadingTeamPace[season]) return []
    try {
      setLoadingTeamPace(prev => ({ ...prev, [season]: true }))
      const response = await fetch(`/data/teampace-${season}.json`)
      if (!response.ok) throw new Error('Team pace data not found')
      const teamPaceData = await response.json()
      setTeamPaceCache(prev => ({ ...prev, [season]: teamPaceData }))
      setLoadingTeamPace(prev => ({ ...prev, [season]: false }))
      return teamPaceData
    } catch (error) {
      console.error(`Error loading team pace for season ${season}:`, error)
      setTeamPaceCache(prev => ({ ...prev, [season]: [] }))
      setLoadingTeamPace(prev => ({ ...prev, [season]: false }))
      return []
    }
  }, [teamPaceCache, loadingTeamPace])

  const loadClutchForSeason = useCallback(async (season) => {
    if (clutchCache[season]) return clutchCache[season]
    if (loadingClutch[season]) return null
    try {
      setLoadingClutch(prev => ({ ...prev, [season]: true }))
      const response = await fetch(`/data/clutch-${season}.json`)
      if (!response.ok) throw new Error('Clutch data not found')
      const clutchData = await response.json()
      setClutchCache(prev => ({ ...prev, [season]: clutchData }))
      setLoadingClutch(prev => ({ ...prev, [season]: false }))
      return clutchData
    } catch (error) {
      console.error(`Error loading clutch data for season ${season}:`, error)
      setClutchCache(prev => ({ ...prev, [season]: {} }))
      setLoadingClutch(prev => ({ ...prev, [season]: false }))
      return null
    }
  }, [clutchCache, loadingClutch])

  // Per-player on/off ratings for one season (~150 KB instead of the 5-7 MB lineup file).
  // The ref dedupes calls made in the same render, e.g. two teams in one season.
  const loadOnOffForSeason = useCallback((season) => {
    if (onOffRequestsRef.current[season]) return onOffRequestsRef.current[season]
    setLoadingOnOff(prev => ({ ...prev, [season]: true }))
    const request = fetch(`/data/onoff-${season}.json`)
      .then(response => {
        if (!response.ok) throw new Error('On/off data not found')
        return response.json()
      })
      .catch(error => {
        console.error(`Error loading on/off data for season ${season}:`, error)
        return {}
      })
      .then(onOffData => {
        setOnOffCache(prev => ({ ...prev, [season]: onOffData }))
        setLoadingOnOff(prev => ({ ...prev, [season]: false }))
        return onOffData
      })
    onOffRequestsRef.current[season] = request
    return request
  }, [])

  const activeGroupId = routeMatch?.route.navGroupId || getActiveGroup(activeTab)

  return (
    <>
      <div className="min-h-screen bg-acb-50">
        <SiteHeader items={NAV} paths={TAB_PATHS} activeTab={activeTab} activeGroupId={activeGroupId} />

        {/* main content */}
        <main className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-6">
          {pathNeedsNormalization ? (
            <Navigate to={`${normalizedPathname}${location.search}`} replace />
          ) : missingResources.length > 0 && !loadError ? (
            onPrerenderedPage ? (
              <PrerenderedContent html={prerenderedPage.html} status="Cargando datos…" />
            ) : (
              <div className="flex min-h-[40vh] items-center justify-center text-acb-500" role="status" aria-live="polite">
                Cargando datos...
              </div>
            )
          ) : loadError ? (
            <div className="mx-auto my-16 max-w-md rounded-lg border border-negative-200 bg-white p-6 text-center shadow-sm" role="alert">
              <h1 className="text-xl font-semibold text-acb-900">No se pueden mostrar los datos</h1>
              <p className="mt-2 text-sm text-acb-600">{loadError}</p>
              <button
                type="button"
                onClick={() => setRetryToken(token => token + 1)}
                className="mt-5 rounded-lg bg-acb-900 px-4 py-2 text-sm font-medium text-white hover:bg-acb-800"
              >
                Reintentar
              </button>
            </div>
          ) : canonicalResolution?.status === 'redirect' ? (
            <Navigate to={canonicalResolution.to} replace />
          ) : canonicalResolution?.status === 'not-found' ? (
            <RouteProblem title="Enlace no encontrado" message="La entidad indicada en este enlace no existe o ya no está disponible." />
          ) : canonicalResolution?.status === 'ambiguous' ? (
            <RouteProblem title="El enlace necesita más información" message="Hay más de un jugador con ese nombre. Abre la herramienta y selecciona el jugador correcto." />
          ) : (
            <Suspense fallback={onPrerenderedPage
              ? <PrerenderedContent html={prerenderedPage.html} status="Cargando herramienta…" />
              : <div className="py-16 text-center text-acb-500" role="status">Cargando herramienta...</div>}>
              <Routes>
                <Route path="/" element={<Home />} />
                <Route path={buildTeamStatsPath()} element={<TeamStats teams={data.teamsByStage} teamLogos={data.teamLogos} />} />
                {[buildTeamProfilePath(), `${buildTeamProfilePath()}/:teamId`].map(path => (
                  <Route key={path} path={path} element={
                    <TeamFingerprint
                      teams={data.teams}
                      players={namedPlayers}
                      playerBio={data.playerBio}
                      teamLogos={data.teamLogos}
                      loadShotsForSeason={loadShotsForSeason}
                      shotsCache={shotsCache}
                      loadingShots={loadingShots}
                    />
                  } />
                ))}
                {[buildTeamComparisonPath(), `${buildTeamComparisonPath()}/:teamAId/:teamBId`].map(path => (
                  <Route key={path} path={path} element={
                    <TeamMatchup
                      teams={data.teams}
                      teamLogos={data.teamLogos}
                      loadTeamPaceForSeason={loadTeamPaceForSeason}
                      teamPaceCache={teamPaceCache}
                      loadingTeamPace={loadingTeamPace}
                      loadClutchForSeason={loadClutchForSeason}
                      clutchCache={clutchCache}
                      loadingClutch={loadingClutch}
                      loadShotsForSeason={loadShotsForSeason}
                      shotsCache={shotsCache}
                      loadingShots={loadingShots}
                    />
                  } />
                ))}
                <Route path={buildFourFactorsPath()} element={<FourFactors teams={data.teams} />} />
                <Route path={buildTeamQuartersPath()} element={
                  <TeamPace
                    teams={data.teams}
                    loadTeamPaceForSeason={loadTeamPaceForSeason}
                    teamPaceCache={teamPaceCache}
                    loadingTeamPace={loadingTeamPace}
                  />
                } />
                <Route path={buildTeamClutchPath()} element={
                  <TeamClutchPage
                    teams={data.teams}
                    loadClutchForSeason={loadClutchForSeason}
                    clutchCache={clutchCache}
                    loadingClutch={loadingClutch}
                  />
                } />
                {[buildGamesPath(), `${buildGamesPath()}/:game`].map(path => (
                  <Route key={path} path={path} element={
                    <GameFlow
                      teams={data.teams}
                      playerRecords={namedPlayerIndex}
                      loadGameFlowForSeason={loadGameFlowForSeason}
                      gameFlowCache={gameFlowCache}
                      loadingGameFlow={loadingGameFlow}
                    />
                  } />
                ))}
                <Route path={buildPlayerStatsPath()} element={<PlayerStats players={namedPlayersByStage} playerBio={data.playerBio} />} />
                {[buildPlayerProfilePath(), `${buildPlayerProfilePath()}/:player`].map(path => (
                  <Route key={path} path={path} element={
                    <PlayerProfile
                      players={namedPlayersByStage}
                      allPlayers={namedPlayers}
                      playerPhotos={data.playerPhotos}
                      playerBio={data.playerBio}
                      loadOnOffForSeason={loadOnOffForSeason}
                      onOffCache={onOffCache}
                      loadingOnOff={loadingOnOff}
                      loadClutchForSeason={loadClutchForSeason}
                      clutchCache={clutchCache}
                      loadingClutch={loadingClutch}
                    />
                  } />
                ))}
                {[buildPlayerSimilarityPath(), `${buildPlayerSimilarityPath()}/:player`].map(path => (
                  <Route key={path} path={path} element={<PlayerSimilarity players={namedPlayers} similarity={data.similarity} />} />
                ))}
                {[buildPlayerComparisonPath(), `${buildPlayerComparisonPath()}/:playerA/:playerB`].map(path => (
                  <Route key={path} path={path} element={
                    <PlayerComparison
                      players={namedPlayers}
                      playerPhotos={data.playerPhotos}
                      playerBio={data.playerBio}
                      loadOnOffForSeason={loadOnOffForSeason}
                      onOffCache={onOffCache}
                      loadingOnOff={loadingOnOff}
                    />
                  } />
                ))}
                <Route path={buildPlayerClutchPath()} element={
                  <ClutchStats
                    teams={data.teams}
                    players={namedPlayerIndex}
                    playerBio={data.playerBio}
                    loadClutchForSeason={loadClutchForSeason}
                    clutchCache={clutchCache}
                    loadingClutch={loadingClutch}
                  />
                } />
                {[buildLineupAnalysisPath(), `${buildLineupAnalysisPath()}/:teamId`].map(path => (
                  <Route key={path} path={path} element={
                    <LineupAnalysis
                      teams={data.teams}
                      loadLineupsForSeason={loadLineupsForSeason}
                      lineupsCache={lineupsCache}
                      loadingLineups={loadingLineups}
                      playerPhotos={data.playerPhotos}
                      playerRecords={namedPlayerIndex}
                    />
                  } />
                ))}
                <Route path={buildLineupRankingsPath()} element={
                  <LineupRankings
                    teams={data.teams}
                    loadLineupsForSeason={loadLineupsForSeason}
                    lineupsCache={lineupsCache}
                    loadingLineups={loadingLineups}
                    playerRecords={namedPlayerIndex}
                  />
                } />
                {[buildShotChartsPath(), `${buildShotChartsPath()}/equipo/:teamId`, `${buildShotChartsPath()}/jugador/:player`].map(path => (
                  <Route key={path} path={path} element={
                    <ShotCharts
                      loadShotsForSeason={loadShotsForSeason}
                      shotsCache={shotsCache}
                      loadingShots={loadingShots}
                      teams={data.teams}
                      players={namedPlayerIndex}
                      playerPhotos={data.playerPhotos}
                    />
                  } />
                ))}
                <Route path={buildZoneLeadersPath()} element={
                  <ZoneLeaders
                    loadShotsForSeason={loadShotsForSeason}
                    shotsCache={shotsCache}
                    loadingShots={loadingShots}
                    teams={data.teams}
                    players={namedPlayerIndex}
                    playerPhotos={data.playerPhotos}
                  />
                } />
                <Route path={buildAboutPath()} element={<About />} />
                <Route path={buildContactPath()} element={<Contact />} />
                {ROUTE_MANIFEST.flatMap(route => route.legacyPatterns.map(path => (
                  <Route key={`legacy:${path}`} path={path} element={<LegacyRedirect context={routingContext} />} />
                )))}
                <Route path="/tiro" element={<LegacyRedirect context={routingContext} />} />
                <Route path="*" element={
                  <RouteProblem title="Página no encontrada" message="La dirección no corresponde a ninguna herramienta de openACB." />
                } />
              </Routes>
            </Suspense>
          )}
        </main>

        <footer className="siteFooter">
          <div className="siteFooterInner">
            <p className="siteFooterNote">
              <span>hecho con cariño por</span>
              <a href="https://juantorrecillas.es">juan torrecillas</a>
              <span className="siteFooterLemon" role="img" aria-label="limón">🍋</span>
            </p>
            <a className="siteFooterSocial" href="https://x.com/openacb" target="_blank" rel="noopener noreferrer" aria-label="openACB en X (@openacb)">
              <svg viewBox="0 0 24 24" width="14" height="14" fill="currentColor" aria-hidden="true">
                <path d="M18.244 2.25h3.308l-7.227 8.26 8.502 11.24H16.17l-5.214-6.817L4.99 22.75H1.68l7.73-8.835L1.254 2.25H8.08l4.713 6.231zm-1.161 17.52h1.833L7.084 4.126H5.117z" />
              </svg>
              @openacb
            </a>
          </div>
        </footer>
      </div>
      <Analytics />
    </>
  )
}

export default App
