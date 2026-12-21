package com.client.domain.repository;

import com.client.domain.model.Pasflpcb;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: PASFLPCB
 * @citation cpy/PASFLPCB.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface PasflpcbRepository extends JpaRepository<Pasflpcb, String> {
}
