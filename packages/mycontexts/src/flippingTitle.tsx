import React, { useEffect, useRef, useState } from 'react';
import { i18next } from 'perspectives-react';

interface FlippingTitleProps {
  title: string;
  userRoleType?: string;
  revertAfterMs?: number;
  showTitleClass?: string;
  showRoleClass?: string;
  helpModeActive?: boolean;
  onHelpTarget?: (anchor: HTMLElement) => void;
}

const FlippingTitle: React.FC<FlippingTitleProps> = ({ 
  title, 
  userRoleType, 
  revertAfterMs = 3000, 
  showTitleClass = "text-light", 
  showRoleClass = "text-dark bg-primary-subtle p-1 rounded",
  helpModeActive = false,
  onHelpTarget,
}) => {
  const [showUserRole, setShowUserRole] = useState<boolean>(false);
  const [timer, setTimer] = useState<number | null>(null);
  const [canShowBoth, setCanShowBoth] = useState<boolean>(false);

  const headingRef = useRef<HTMLSpanElement | null>(null);
  const measureRef = useRef<HTMLSpanElement | null>(null);

  // Format the role type to be more readable
  const formattedRoleType = userRoleType ? i18next.t("flipping_title", {ns: 'mycontexts', userRoleType }) : '';
  const youAre = i18next.t("you_are", {ns: 'mycontexts'});
  const wordIn = i18next.t("word_in", {ns: 'mycontexts'});
  
  // Determine if there is enough space to show both title and role
  // side by side. We measure a hidden span with the combined text
  // and compare it to the available width in the brand area.
  useEffect(() => {
    const updateCanShowBoth = () => {
      if (!userRoleType || !headingRef.current || !measureRef.current) {
        setCanShowBoth(false);
        return;
      }

      const headingEl = headingRef.current;

      // Find the enclosing navbar and the elements that form the
      // true horizontal boundaries: context actions on the left
      // and the help button on the right.
      const navbarEl = headingEl.closest('#top-navbar') as HTMLElement | null
        || document.getElementById('top-navbar');

      if (!navbarEl) {
        setCanShowBoth(false);
        return;
      }

      const leftEl = navbarEl.querySelector('#context-actions-dropdown') as HTMLElement | null;
      const rightEl = navbarEl.querySelector('.help-mode-toggle') as HTMLElement | null;

      if (!leftEl || !rightEl) {
        setCanShowBoth(false);
        return;
      }

      const leftRect = leftEl.getBoundingClientRect();
      const rightRect = rightEl.getBoundingClientRect();

      // Available horizontal space for the title+role is the gap
      // between context actions and the help button, minus padding.
      const horizontalPadding = 16; // px total safety margin
      const availableWidth = Math.max(rightRect.left - leftRect.right - horizontalPadding, 0);

      const combinedWidth = measureRef.current.offsetWidth;
      
      setCanShowBoth(prev => {
        const next = combinedWidth <= availableWidth;
        return prev === next ? prev : next;
      });
    };

    updateCanShowBoth();
    window.addEventListener('resize', updateCanShowBoth);
    return () => {
      window.removeEventListener('resize', updateCanShowBoth);
    };
  }, [title, formattedRoleType, userRoleType]);

  // Function to show role type and then revert
  const flipToRoleAndRevert = () => {
    setShowUserRole(true);
    
    // Clear any existing timer
    if (timer) {
      window.clearTimeout(timer);
    }
    
    // Set new timer to revert back to title
    const newTimer = window.setTimeout(() => {
      setShowUserRole(false);
    }, revertAfterMs);
    
    setTimer(newTimer as unknown as number);
  };

  // Show role type briefly on initial render
  useEffect(() => {
    if (userRoleType) {
      flipToRoleAndRevert();
    }
    
    // Clean up timer on unmount
    return () => {
      if (timer) {
        window.clearTimeout(timer);
      }
    };
  }, [userRoleType]); // Re-run when userRoleType changes

  // If there is enough space and we have a role, show both title
  // and role statically; otherwise, use the flipping behaviour.
  const interactive = helpModeActive && !!onHelpTarget;
  const activate = (element: HTMLElement) => onHelpTarget?.(element);

  return (
    <span
      ref={headingRef}
      className={`${interactive ? 'cursor-pointer' : ''} ${helpModeActive ? 'help-target-active' : ''} ${!canShowBoth && showUserRole ? showRoleClass : showTitleClass}`}
      onClick={interactive ? event => activate(event.currentTarget) : undefined}
      onKeyDown={interactive ? (e => {
        if (e.key === 'Enter' || e.key === ' ') {
          activate(e.currentTarget);
          e.preventDefault();
        }
      }) : undefined}
      tabIndex={interactive ? 0 : undefined}
      role={interactive ? 'button' : undefined}
      aria-label={interactive ? i18next.t('help_context_target', { ns: 'mycontexts', context: title }) : undefined}
      style={{ position: 'relative', display: 'block' }}
    >
      {/* Hidden measurement span for combined title + role text */}
      <span
        ref={measureRef}
        aria-hidden="true"
        style={{
          position: 'absolute',
          visibility: 'hidden',
          whiteSpace: 'nowrap',
          pointerEvents: 'none',
        }}
      >
        {formattedRoleType ? `${youAre}${formattedRoleType}${wordIn}${title}` : title}
      </span>

      {canShowBoth && formattedRoleType
        ? (
          <>
            <span className={showTitleClass}>{youAre}{formattedRoleType}</span>
            {wordIn}
            <span className={showTitleClass}>{title}</span>
          </>
        )
        : (showUserRole ? formattedRoleType : title)}
    </span>
  );
};

export default FlippingTitle;