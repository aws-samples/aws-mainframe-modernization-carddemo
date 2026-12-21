package com.client.domain.repository;

import com.client.domain.model.Pautbpcb;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: PAUTBPCB
 * @citation cpy/PAUTBPCB.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface PautbpcbRepository extends JpaRepository<Pautbpcb, String> {
}
