package com.client.domain.repository;

import com.client.domain.model.Padflpcb;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: PADFLPCB
 * @citation cpy/PADFLPCB.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface PadflpcbRepository extends JpaRepository<Padflpcb, String> {
}
