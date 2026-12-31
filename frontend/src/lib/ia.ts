/**
 * El menú con IA está en «Próximamente» salvo que se defina `VITE_IA_ACTIVA=true`
 * (en `frontend/.env` para probarlo en local, o en Vercel para publicarlo).
 */
export const iaActiva = () => import.meta.env.VITE_IA_ACTIVA === "true";
