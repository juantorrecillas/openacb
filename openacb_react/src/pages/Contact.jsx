import { Code, Github, Globe, Mail } from 'lucide-react'
import { contactInfo } from '../data/contact.js'
import styles from './Contact.module.css'

function XIcon({ className, size }) {
  return (
    <svg className={className} viewBox="0 0 24 24" width={size} height={size} fill="currentColor" aria-hidden="true">
      <path d="M18.244 2.25h3.308l-7.227 8.26 8.502 11.24H16.17l-5.214-6.817L4.99 22.75H1.68l7.73-8.835L1.254 2.25H8.08l4.713 6.231zm-1.161 17.52h1.833L7.084 4.126H5.117z" />
    </svg>
  )
}

function ExternalLink({ href, children, className, ariaLabel }) {
  return (
    <a href={href} target="_blank" rel="noopener noreferrer" className={className} aria-label={ariaLabel}>
      {children}
    </a>
  )
}

export default function Contact() {
  return (
    <div className={styles.page}>
      <h1 className={styles.visuallyHidden}>Contacto</h1>
      <div className={styles.document}>
        <section className={styles.authorSection} aria-labelledby="author-title">
          <h2 id="author-title">Sobre mí</h2>
          <p><strong>Juan Torrecillas.</strong> Soy Analista de Política Económica en el Joint Research Centre de la Comisión Europea. Como académico y aficionado al baloncesto, me alegra ver que el uso de la analítica y la estadística avanzada se hace más común. Con esta herramienta, tanto para aficionados como para amantes del dato, quiero hacer la perspectiva analítica accesible para todo el mundo. Que cada vez que alguien entre al sitio consiga llevarse algo nuevo aprendido en su mochila.</p>
          <div className={styles.socialLinks}>
            <ExternalLink href={contactInfo.x} ariaLabel="Perfil de Juan Torrecillas en X">
              <XIcon className={styles.xIcon} />
              X
            </ExternalLink>
            <ExternalLink href={contactInfo.website}><Globe aria-hidden="true" size={17} />Web personal</ExternalLink>
            <ExternalLink href={contactInfo.github}><Github aria-hidden="true" size={17} />GitHub</ExternalLink>
            <a href={`mailto:${contactInfo.email}`}><Mail aria-hidden="true" size={17} />Email</a>
          </div>
        </section>

        <section className={styles.contactSection} aria-labelledby="contact-title">
          <h2 id="contact-title">Contacto</h2>
          <div className={styles.contactBody}>
            <p>Si la información que has visto en esta web te ha sido de utilidad, por favor, no dudes en hacérmelo saber escribiéndome a un correo. También puedes contactar conmigo por RRSS, o abrir un issue en GitHub si encuentras algún problema.</p>
            <div className={styles.contactLinks}>
              <a href={`mailto:${contactInfo.email}`}>
                <Mail aria-hidden="true" size={19} />
                <span>{contactInfo.email}</span>
              </a>
              <ExternalLink href={contactInfo.website}>
                <Globe aria-hidden="true" size={19} />
                <span>{contactInfo.website}</span>
              </ExternalLink>
              <ExternalLink href={contactInfo.github}>
                <Code aria-hidden="true" size={19} />
                <span>Ver código en GitHub</span>
              </ExternalLink>
              <ExternalLink href={contactInfo.projectX}>
                <XIcon size={19} />
                <span>@openacb en X</span>
              </ExternalLink>
            </div>
          </div>
        </section>
      </div>
    </div>
  )
}
