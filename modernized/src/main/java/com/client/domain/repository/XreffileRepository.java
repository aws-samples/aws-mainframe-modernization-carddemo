package com.client.domain.repository;

import com.client.domain.model.Xreffile;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: XREFFILE
 * @citation cpy/XREFFILE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface XreffileRepository extends JpaRepository<Xreffile, String> {
}
